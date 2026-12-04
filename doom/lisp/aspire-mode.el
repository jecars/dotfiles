;;; aspire-mode.el --- Emacs frontend for the Aspire CLI -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Joshua Carrasco
;;
;; Author: Joshua Carrasco <mail@joshuacarrasco.com>
;; Version: 0.2.4
;; Package-Requires: ((emacs "29.1") (transient "0.7.0"))
;; Keywords: tools, processes, dotnet
;; URL: https://aspire.dev/
;;
;; This file is not part of GNU Emacs.
;;
;; This program is free software: you can redistribute it and/or modify
;; it under the terms of the GNU General Public License as published by
;; the Free Software Foundation, either version 3 of the License, or
;; (at your option) any later version.
;;
;; This program is distributed in the hope that it will be useful,
;; but WITHOUT ANY WARRANTY; without even the implied warranty of
;; MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
;; GNU General Public License for more details.

;;; Commentary:

;; aspire-mode.el is an Emacs-native frontend for a running Aspire AppHost.
;; It deliberately uses the Aspire CLI as its transport and source of truth.
;;
;; The main entry point is `aspire-mode'.  It opens a live resource table for
;; the current project.  A single background `aspire logs --follow' process is
;; split into stable, project-scoped buffers such as:
;;
;;   *aspire:ExampleApp/api*
;;   *aspire:ExampleApp/web*
;;   *aspire:ExampleApp/worker*
;;
;; This makes ordinary `switch-to-buffer' the fast path between services.
;; The resource table and every log buffer also expose direct lifecycle keys
;; and a Transient dispatcher.
;;
;; No configuration is performed when this library is loaded.  It does not
;; start, stop, or connect to an AppHost until an interactive command is used.
;;
;; Suggested manual loading:
;;
;;   M-x load-file RET ~/.config/doom/lisp/aspire-mode.el RET
;;   M-x aspire-mode
;;
;; Primary keys in resource and log buffers:
;;
;;   RET / l  visit logs        r  restart       R  rebuild
;;   s        start/stop        x  any command   g  refresh
;;   d        details           o  endpoint      D  dashboard
;;   S        start AppHost     K  stop AppHost  X  restart AppHost
;;   n / p    next/previous line   f / b  forward/backward character
;;   a / ?    command menu      q  bury buffer

;;; Code:

(require 'ansi-color)
(require 'cl-lib)
(require 'compile)
(require 'json)
(require 'seq)
(require 'subr-x)
(require 'vtable)
(require 'transient)

(declare-function evil-define-key* "evil-core"
                  (state keymap key def &rest bindings))

(defgroup aspire-mode nil
  "Emacs frontend for the Aspire CLI."
  :group 'tools
  :prefix "aspire-mode-")

(defcustom aspire-mode-executable "aspire"
  "Name or absolute path of the Aspire CLI executable."
  :type 'file
  :group 'aspire-mode)

(defcustom aspire-mode-initial-log-lines 500
  "Number of existing console-log lines requested when connecting.

The Aspire CLI controls the exact interpretation of this value.  Set it to
nil to omit `--tail' and request the CLI default."
  :type '(choice (const :tag "Aspire default" nil) integer)
  :group 'aspire-mode)

(defcustom aspire-mode-maximum-buffer-lines 5000
  "Maximum number of lines retained in each console-log buffer.

Set this to nil to retain all received lines."
  :type '(choice (const :tag "Unlimited" nil) integer)
  :group 'aspire-mode)

(defcustom aspire-mode-show-hidden-resources nil
  "Whether the resource table includes Aspire's hidden resources."
  :type 'boolean
  :group 'aspire-mode)

(defcustom aspire-mode-confirm-apphost-stop t
  "Whether restarting an entire AppHost with `X' requires confirmation.

The `K' stop command never asks for confirmation."
  :type 'boolean
  :group 'aspire-mode)

(defcustom aspire-mode-reconnect-delay 2.0
  "Seconds before reconnecting streams after an unexpected disconnect."
  :type 'number
  :group 'aspire-mode)

(defcustom aspire-mode-pop-to-command-buffer-on-success nil
  "Whether successful non-interactive commands display their output buffer."
  :type 'boolean
  :group 'aspire-mode)

(defcustom aspire-mode-auto-enable-corepack t
  "Whether to expose Corepack package-manager shims to the AppHost.

When `pnpm' is not already available, Aspire Mode lazily resolves the default
NVM Node installation and looks for Corepack there.  If Corepack is available
but its shims are not, they are created below
`aspire-mode-corepack-shim-directory'.  The resulting PATH is used only for
Aspire child processes; neither Emacs nor the user's shell is modified."
  :type 'boolean
  :group 'aspire-mode)

(defcustom aspire-mode-corepack-shim-directory
  (locate-user-emacs-file "cache/aspire-mode/corepack/")
  "Directory under which Aspire Mode stores lazily created Corepack shims."
  :type 'directory
  :group 'aspire-mode)

(defface aspire-mode-running-face
  '((t :inherit success))
  "Face for running and healthy resources."
  :group 'aspire-mode)

(defface aspire-mode-warning-face
  '((t :inherit warning))
  "Face for transitional or degraded resources."
  :group 'aspire-mode)

(defface aspire-mode-error-face
  '((t :inherit error))
  "Face for failed or unhealthy resources."
  :group 'aspire-mode)

(defface aspire-mode-system-face
  '((t :inherit font-lock-comment-face))
  "Face for messages generated by Aspire rather than an application."
  :group 'aspire-mode)

(cl-defstruct (aspire-mode--session
               (:constructor aspire-mode--make-session))
  key
  root
  apphost
  name
  state
  dashboard-url
  resources
  status-buffer
  command-buffer
  log-process
  status-process
  log-fragment
  status-fragment
  reconnect-timer
  refresh-process
  (lifecycle-generation 0))

(defvar aspire-mode--sessions (make-hash-table :test #'equal)
  "Known Aspire sessions keyed by Aspire configuration scope.")

(defvar aspire-mode--extra-process-path nil
  "Directories prepended to PATH only for Aspire child processes.")

(defvar-local aspire-mode--session nil
  "Aspire session associated with the current buffer.")

(defvar-local aspire-mode--resource-name nil
  "Aspire display name associated with the current resource buffer.")

(defvar-local aspire-mode--details-start nil
  "Marker at the start of the resource selection details.")

(defvar-local aspire-mode--selected-resource nil
  "Resource name currently shown in the selection details.")

(defvar-local aspire-mode--table nil
  "Current vtable in the resource buffer.")

(defvar-local aspire-mode--table-width nil
  "Window width used for the current resource table layout.")

(defvar aspire-mode-resource-list-mode-map)

(defvar-local aspire-mode--command-resource nil
  "Resource whose command process owns the current output buffer.")

(defvar-local aspire-mode--follow-output t
  "Whether a log buffer keeps visible windows pinned to its end.")

(defvar-local aspire-mode--trim-counter 0
  "Number of insertions since the current log buffer was last trimmed.")

(defconst aspire-mode--standard-resource-commands
  '("start" "stop" "restart" "rebuild")
  "Resource commands that never require extra arguments.")

(defun aspire-mode--alist-get (key object)
  "Return string KEY from JSON alist OBJECT."
  (alist-get key object nil nil #'string=))

(defun aspire-mode--key-string (key)
  "Return JSON alist KEY as a string."
  (if (symbolp key) (symbol-name key) key))

(defun aspire-mode--json-read (text)
  "Parse JSON TEXT into string-keyed alists and lists."
  (json-parse-string text
                     :object-type 'alist
                     :array-type 'list
                     :null-object nil
                     :false-object nil))

(defun aspire-mode--canonical-path (path)
  "Return a stable canonical representation of PATH."
  (condition-case nil
      (file-truename path)
    (file-error (expand-file-name path))))

(defun aspire-mode--url-origin (url)
  "Return URL's scheme and authority, or nil when URL is absent."
  (when (and url
             (string-match "\\`\\([[:alpha:]][[:alnum:]+.-]*://[^/]+\\)" url))
    (match-string 1 url)))

(defun aspire-mode--legacy-config-root (directory)
  "Return the legacy Aspire settings root above DIRECTORY, if any."
  (locate-dominating-file
   directory
   (lambda (candidate)
     (file-regular-p
      (expand-file-name ".aspire/settings.json" candidate)))))

(defun aspire-mode--resolution-root (&optional directory)
  "Return Aspire's configuration scope for DIRECTORY.

The rooted `aspire.config.json' takes precedence.  Legacy
`.aspire/settings.json' is recognized for migration compatibility.  Without
either file, preserve DIRECTORY exactly so Aspire searches that directory and
its descendants using its native discovery rules."
  (let ((directory
         (file-name-as-directory
          (expand-file-name (or directory default-directory)))))
    (file-name-as-directory
     (expand-file-name
      (or (locate-dominating-file directory "aspire.config.json")
          (aspire-mode--legacy-config-root directory)
          directory)))))

(defun aspire-mode--derive-session-name (root)
  "Return a concise session name for Aspire scope ROOT."
  (let ((root-name
         (file-name-nondirectory (directory-file-name root))))
    (if (string-empty-p root-name)
        "Aspire"
      root-name)))

(defun aspire-mode--session-for-directory (&optional directory)
  "Return or create the Aspire CLI session resolved from DIRECTORY."
  (let* ((root (aspire-mode--resolution-root directory))
         (key (aspire-mode--canonical-path root)))
    (or (gethash key aspire-mode--sessions)
        (let ((session
               (aspire-mode--make-session
                :key key
                :root root
                :apphost nil
                :name (aspire-mode--derive-session-name root)
                :state "Unknown"
                :resources (make-hash-table :test #'equal)
                :log-fragment ""
                :status-fragment "")))
          (puthash key session aspire-mode--sessions)
          session))))

(defun aspire-mode--context-session ()
  "Return the current buffer's Aspire session or prompt from known sessions."
  (or aspire-mode--session
      (let ((sessions nil))
        (maphash (lambda (_key session) (push session sessions))
                 aspire-mode--sessions)
        (pcase sessions
          (`() (aspire-mode--session-for-directory))
          (`(,only) only)
          (_
           (let* ((choices
                   (mapcar (lambda (session)
                             (cons (format "%s — %s"
                                           (aspire-mode--session-name session)
                                           (aspire-mode--session-root session))
                                   session))
                           sessions))
                  (choice (completing-read "Aspire session: " choices nil t)))
             (cdr (assoc choice choices))))))))

(defun aspire-mode--buffer-name (session suffix)
  "Return SESSION's buffer name using SUFFIX."
  (format "*aspire:%s/%s*" (aspire-mode--session-name session) suffix))

(defun aspire-mode--status-buffer (session)
  "Return SESSION's live resource table buffer, creating it if necessary."
  (or (and (buffer-live-p (aspire-mode--session-status-buffer session))
           (aspire-mode--session-status-buffer session))
      (let ((buffer
             (get-buffer-create
              (aspire-mode--buffer-name session "resources"))))
        (setf (aspire-mode--session-status-buffer session) buffer)
        (with-current-buffer buffer
          (aspire-mode-resource-list-mode)
          (setq-local aspire-mode--session session)
          (setq-local default-directory (aspire-mode--session-root session)))
        buffer)))

(defun aspire-mode--command-buffer (session)
  "Return SESSION's command output buffer."
  (or (and (buffer-live-p (aspire-mode--session-command-buffer session))
           (aspire-mode--session-command-buffer session))
      (let ((buffer
             (get-buffer-create
              (aspire-mode--buffer-name session "commands"))))
        (setf (aspire-mode--session-command-buffer session) buffer)
        (with-current-buffer buffer
          (compilation-mode)
          (setq-local aspire-mode--session session)
          (setq-local default-directory (aspire-mode--session-root session)))
        buffer)))

(defun aspire-mode--resource-command-buffer (session resource-name)
  "Return SESSION's command output buffer for RESOURCE-NAME."
  (let ((buffer
         (get-buffer-create
          (aspire-mode--buffer-name
           session (format "commands/%s" resource-name)))))
    (with-current-buffer buffer
      (unless (derived-mode-p 'compilation-mode)
        (compilation-mode))
      (setq-local aspire-mode--session session)
      (setq-local aspire-mode--resource-name resource-name)
      (setq-local aspire-mode--command-resource resource-name)
      (setq-local default-directory (aspire-mode--session-root session)))
    buffer))

(defun aspire-mode--resource-command-running-p (session)
  "Return non-nil if a resource command is running for SESSION."
  (cl-some
   (lambda (buffer)
     (and (eq (buffer-local-value 'aspire-mode--session buffer) session)
          (buffer-local-value 'aspire-mode--command-resource buffer)
          (aspire-mode--process-live-p (get-buffer-process buffer))))
   (buffer-list)))

(defun aspire-mode--process-live-p (process)
  "Return non-nil when PROCESS is live."
  (and (processp process) (process-live-p process)))

(defun aspire-mode--environment-with-path (directories)
  "Return `process-environment' with DIRECTORIES prepended to PATH."
  (let* ((separator (if (characterp path-separator)
                        (char-to-string path-separator)
                      path-separator))
         (current (split-string (or (getenv "PATH") "") separator t))
         (path (mapconcat #'identity
                          (delete-dups (append directories current))
                          separator)))
    (cons (concat "PATH=" path)
          (seq-remove (lambda (entry) (string-prefix-p "PATH=" entry))
                      process-environment))))

(defun aspire-mode--process-environment ()
  "Return the environment inherited by Aspire child processes."
  (aspire-mode--environment-with-path aspire-mode--extra-process-path))

(defun aspire-mode--apphost-command-running-p (session)
  "Return non-nil while SESSION has an AppHost-wide command in flight."
  (when-let* ((buffer (aspire-mode--session-command-buffer session)))
    (and (buffer-live-p buffer)
         (aspire-mode--process-live-p (get-buffer-process buffer)))))

(defun aspire-mode--invalidate-refresh (session)
  "Discard a pending status refresh before SESSION changes lifecycle state."
  (cl-incf (aspire-mode--session-lifecycle-generation session))
  (when-let* ((process (aspire-mode--session-refresh-process session)))
    (when (aspire-mode--process-live-p process)
      (delete-process process)))
  (setf (aspire-mode--session-refresh-process session) nil))

(defun aspire-mode--executable-find-with-path (executable directories)
  "Find EXECUTABLE with DIRECTORIES prepended to the current PATH."
  (let ((exec-path (delete-dups (append directories exec-path)))
        (process-environment
         (aspire-mode--environment-with-path directories)))
    (executable-find executable)))

(defun aspire-mode--nvm-default-bin ()
  "Return the bin directory for NVM's default Node version, if available.

NVM is sourced only for this lookup.  This preserves lazy shell startup while
letting a GUI Emacs process discover the same default Node toolchain."
  (let* ((nvm-directory
          (file-name-as-directory
           (expand-file-name (or (getenv "NVM_DIR") "~/.nvm"))))
         (nvm-script (expand-file-name "nvm.sh" nvm-directory)))
    (when (file-readable-p nvm-script)
      (with-temp-buffer
        (let ((process-environment
               (cons (concat "NVM_DIR=" nvm-directory)
                     (seq-remove
                      (lambda (entry) (string-prefix-p "NVM_DIR=" entry))
                      process-environment))))
          (when (zerop
                 (call-process
                  shell-file-name nil t nil "-c"
                  (format ". %s >/dev/null 2>&1 && nvm which default"
                          (shell-quote-argument nvm-script))))
            (goto-char (point-max))
            (skip-chars-backward "\n\r")
            (let ((node
                   (string-trim
                    (buffer-substring-no-properties
                     (line-beginning-position) (line-end-position)))))
              (when (file-executable-p node)
                (file-name-directory node)))))))))

(defun aspire-mode--corepack-shim-directory (corepack)
  "Return a stable shim directory associated with COREPACK."
  (expand-file-name
   (substring (secure-hash 'sha1 (aspire-mode--canonical-path corepack)) 0 12)
   aspire-mode-corepack-shim-directory))

(defun aspire-mode--enable-corepack-shims (corepack tool-bin)
  "Enable package-manager shims for COREPACK and return their directory.

TOOL-BIN is prepended to PATH so Corepack runs under its matching Node binary."
  (let* ((shim-directory (aspire-mode--corepack-shim-directory corepack))
         (pnpm (expand-file-name "pnpm" shim-directory)))
    (unless (file-executable-p pnpm)
      (make-directory shim-directory t)
      (with-temp-buffer
        (let ((process-environment
               (aspire-mode--environment-with-path (list tool-bin))))
          (unless (zerop
                   (call-process corepack nil t nil
                                 "enable" "--install-directory"
                                 shim-directory))
            (message "Aspire: Corepack setup failed: %s"
                     (string-trim (buffer-string)))))))
    (when (file-executable-p pnpm) shim-directory)))

(defun aspire-mode--prepare-javascript-toolchain ()
  "Make a Corepack-managed package manager available to the AppHost.

This is intentionally lazy and does not alter the global Emacs environment."
  (when (and aspire-mode-auto-enable-corepack
             (not (aspire-mode--executable-find-with-path
                   "pnpm" aspire-mode--extra-process-path)))
    (let* ((nvm-bin (aspire-mode--nvm-default-bin))
           (tool-directories (delq nil (list nvm-bin)))
           (pnpm (aspire-mode--executable-find-with-path
                  "pnpm" tool-directories)))
      (cond
       (pnpm
        (setq aspire-mode--extra-process-path tool-directories))
       ((let* ((corepack
                (aspire-mode--executable-find-with-path
                 "corepack" tool-directories))
               (tool-bin (and corepack (file-name-directory corepack)))
               (shim-directory
                (and corepack
                     (aspire-mode--enable-corepack-shims corepack tool-bin))))
          (when shim-directory
            (setq aspire-mode--extra-process-path
                  (delete-dups (list shim-directory tool-bin)))
            t)))
       (t
        (message "Aspire: pnpm is unavailable and Corepack was not found"))))))

(defun aspire-mode--base-command (_session arguments)
  "Build an Aspire command from ARGUMENTS.

AppHost selection is intentionally omitted.  Each process runs from the
session's configuration scope, allowing the Aspire CLI to apply its normal
rooted-config and directory-search semantics."
  (append (list aspire-mode-executable)
          arguments
          (list "--non-interactive" "--nologo")))

(defun aspire-mode--run-capture (session label arguments callback)
  "Run Aspire ARGUMENTS for SESSION and call CALLBACK on completion.

CALLBACK receives SUCCESS, STDOUT and STDERR.  LABEL identifies the temporary
process."
  (let* ((stdout (generate-new-buffer (format " *aspire-%s-out*" label)))
         (stderr (generate-new-buffer (format " *aspire-%s-err*" label)))
         (default-directory (aspire-mode--session-root session))
         (process-environment (aspire-mode--process-environment))
         (command (aspire-mode--base-command session arguments)))
    (make-process
     :name (format "aspire-%s-%s" (aspire-mode--session-name session) label)
     :buffer stdout
     :stderr stderr
     :command command
     :connection-type 'pipe
     :coding 'utf-8-unix
     :noquery t
     :sentinel
     (lambda (process _event)
       (when (memq (process-status process) '(exit signal))
         (let ((success (and (eq (process-status process) 'exit)
                             (zerop (process-exit-status process))))
               (out (when (buffer-live-p stdout)
                      (with-current-buffer stdout (buffer-string))))
               (err (when (buffer-live-p stderr)
                      (with-current-buffer stderr (buffer-string)))))
           (when (buffer-live-p stdout) (kill-buffer stdout))
           (when (buffer-live-p stderr) (kill-buffer stderr))
           (funcall callback success (or out "") (or err ""))))))))

(defun aspire-mode--run-visible
    (session label arguments &optional callback command output-buffer)
  "Run an Aspire command visibly for SESSION.

LABEL describes the operation, ARGUMENTS are passed to Aspire, CALLBACK is
called with its success value after completion, and COMMAND can replace the
normally constructed command list.  OUTPUT-BUFFER isolates a resource command
from other resource commands in the same session."
  (let* ((buffer (or output-buffer (aspire-mode--command-buffer session)))
         (default-directory (aspire-mode--session-root session))
         (process-environment (aspire-mode--process-environment))
         (argv (or command (aspire-mode--base-command session arguments)))
         (existing (get-buffer-process buffer)))
    (when (aspire-mode--process-live-p existing)
      (user-error "An Aspire command is already running for %s"
                  (or (and output-buffer
                           (buffer-local-value 'aspire-mode--command-resource
                                               buffer))
                      (aspire-mode--session-name session))))
    (if output-buffer
        (let ((session-buffer (aspire-mode--session-command-buffer session)))
          (when (and (buffer-live-p session-buffer)
                     (aspire-mode--process-live-p
                      (get-buffer-process session-buffer)))
            (user-error "An AppHost-wide Aspire command is already running")))
      (when (aspire-mode--resource-command-running-p session)
        (user-error "An Aspire resource command is already running")))
    (with-current-buffer buffer
      (let ((inhibit-read-only t))
        (goto-char (point-max))
        (unless (bolp) (insert "\n"))
        (insert (propertize
                 (format "[Aspire: %s]\n" label)
                 'face 'aspire-mode-system-face))))
    (let ((process
           (make-process
            :name (format "aspire-%s-command"
                          (aspire-mode--session-name session))
            :buffer buffer
            :stderr buffer
            :command argv
            :connection-type 'pipe
            :coding 'utf-8-unix
            :noquery t
            :filter #'compilation-filter
            :sentinel
            (lambda (process _event)
              (when (memq (process-status process) '(exit signal))
                (let ((success
                       (and (eq (process-status process) 'exit)
                            (zerop (process-exit-status process)))))
                  (with-current-buffer buffer
                    (let ((inhibit-read-only t))
                      (goto-char (point-max))
                      (insert
                       (propertize
                        (format "\n[%s %s]\n"
                                label
                                (if success "finished" "failed"))
                        'face (if success
                                  'aspire-mode-running-face
                                'aspire-mode-error-face)))))
                  (if success
                      (progn
                        (message "Aspire: %s finished" label)
                        (when aspire-mode-pop-to-command-buffer-on-success
                          (pop-to-buffer buffer)))
                    (pop-to-buffer buffer)
                    (message "Aspire: %s failed; see %s"
                             label (buffer-name buffer)))
                  (when callback (funcall callback success))))))))
      process)))

(defun aspire-mode--run-visible-and-show
    (session label arguments &optional callback command)
  "Run a visible Aspire command and immediately display its output.

Run ARGUMENTS for SESSION under LABEL.  CALLBACK and COMMAND have the same
meaning as in `aspire-mode--run-visible'.  This is used for commands whose
result is the output itself, rather than a resource state change."
  (prog1
      (aspire-mode--run-visible session label arguments callback command)
    (pop-to-buffer (aspire-mode--command-buffer session))))

(defun aspire-mode--resource-face (state health)
  "Return a face appropriate for resource STATE and HEALTH."
  (cond
   ((or (member state '("FailedToStart" "Exited" "Failed" "Error"))
        (member health '("Unhealthy")))
    'aspire-mode-error-face)
   ((or (member state '("Starting" "Stopping" "Waiting" "NotStarted"))
        (member health '("Degraded")))
    'aspire-mode-warning-face)
   ((or (equal state "Running") (equal health "Healthy"))
    'aspire-mode-running-face)
   (t 'default)))

(defun aspire-mode--resource-commands (resource &optional enabled-only)
  "Return RESOURCE's command names.

When ENABLED-ONLY is non-nil, omit commands whose state is not Enabled."
  (let ((commands (aspire-mode--alist-get "commands" resource))
        result)
    (dolist (entry commands (nreverse result))
      (when (or (not enabled-only)
                (equal (aspire-mode--alist-get "state" (cdr entry)) "Enabled"))
        (push (aspire-mode--key-string (car entry)) result)))))

(defun aspire-mode--resource-url-string (resource)
  "Return RESOURCE's endpoint URLs as a concise string."
  (mapconcat
   (lambda (url) (or (aspire-mode--alist-get "url" url) ""))
   (aspire-mode--alist-get "urls" resource)
   ", "))

(defun aspire-mode--compact-endpoint (resource)
  "Return RESOURCE's first endpoint, shortening local URLs for the table."
  (let ((url (aspire-mode--alist-get
              "url" (car (aspire-mode--alist-get "urls" resource)))))
    (if url
        (replace-regexp-in-string "\\`https?://localhost" "" url)
      "")))

(defun aspire-mode--resource-cell (session name column _table)
  "Return the cell for SESSION resource NAME and COLUMN."
  (let* ((resource (gethash name (aspire-mode--session-resources session)))
         (state (aspire-mode--alist-get "state" resource))
         (health (aspire-mode--alist-get "healthStatus" resource))
         (face (aspire-mode--resource-face state health)))
    (pcase column
      (0 (propertize name 'face face))
      (1 (or (aspire-mode--alist-get "resourceType" resource) ""))
      (2 (propertize (or state "") 'face face))
      (3 (propertize (or health "") 'face face))
      (4 (aspire-mode--compact-endpoint resource)))))

(defun aspire-mode--render-summary (session)
  "Insert compact session information for SESSION above the table."
  (let ((running 0)
        (finished 0)
        (other 0)
        (state (aspire-mode--session-state session))
        (root (aspire-mode--session-root session)))
    (maphash
     (lambda (_name resource)
       (pcase (aspire-mode--alist-get "state" resource)
         ("Running" (cl-incf running))
         ("Finished" (cl-incf finished))
         (_ (cl-incf other))))
     (aspire-mode--session-resources session))
    (insert (propertize (format " Aspire / %s" (aspire-mode--session-name session))
                        'face 'bold)
            "   "
            (propertize (format "● %s" state)
                        'face (aspire-mode--resource-face state nil))
            "\n"
            (propertize " Scope      " 'face 'aspire-mode-system-face)
            (propertize (abbreviate-file-name root)
                        'help-echo (format "Scope: %s\nAppHost: %s"
                                           root
                                           (or (aspire-mode--session-apphost session)
                                               "not resolved")))
            "\n"
            (propertize " Resources  " 'face 'aspire-mode-system-face)
            (format "%d running · %d finished" running finished)
            (if (> other 0) (format " · %d other" other) "")
            "\n\n")))

(defun aspire-mode--render-selection ()
  "Show the selected resource below the table without redrawing the table."
  (when (and (markerp aspire-mode--details-start)
             (marker-position aspire-mode--details-start))
    (let* ((name aspire-mode--selected-resource)
           (state (aspire-mode--session-state aspire-mode--session))
           (resource (and (equal state "Running") name
                          (gethash name
                                   (aspire-mode--session-resources
                                    aspire-mode--session))))
           (inhibit-read-only t)
           (inhibit-modification-hooks t))
      (save-excursion
        (goto-char aspire-mode--details-start)
        (delete-region (point) (point-max))
        (when resource
          (insert (propertize (format " %s" name) 'face 'bold) "\n"
                  (propertize " Endpoint  " 'face 'aspire-mode-system-face)
                  (let ((urls (aspire-mode--resource-url-string resource)))
                    (if (string-empty-p urls) "—" urls))
                  "\n"
                  (propertize " Commands  " 'face 'aspire-mode-system-face)
                  (let ((commands (aspire-mode--resource-commands resource t)))
                    (if commands (string-join commands " · ") "—"))
                  "\n"))
        (insert (propertize
                 (cond
                  (resource
                   " RET logs   r restart   R rebuild   s start/stop   x command   ? more")
                  ((equal state "Running")
                   " S restart AppHost   K stop AppHost   g refresh   ? more")
                  ((member state '("Starting" "Stopping"))
                   " ? more")
                  ((equal state "Disconnected")
                   " g reconnect   ? more")
                  (t
                   " S start AppHost   g refresh   ? more"))
                 'face 'aspire-mode-system-face)
                "\n")))))

(defun aspire-mode--update-selection ()
  "Refresh details when point moves to a different vtable resource."
  (when-let* ((name (vtable-current-object)))
    (unless (equal name aspire-mode--selected-resource)
      (setq aspire-mode--selected-resource name)
      (aspire-mode--render-selection))))

(defun aspire-mode--restore-resource (name)
  "Move point to vtable resource NAME, if present."
  (when name
    (goto-char (point-min))
    (when-let* ((match (text-property-search-forward
                        'vtable-object name #'equal)))
      (goto-char (prop-match-beginning match)))))

(defun aspire-mode--render-status (session)
  "Render SESSION's resource table if its buffer exists."
  (when-let* ((buffer (aspire-mode--session-status-buffer session)))
    (when (buffer-live-p buffer)
      (with-selected-window (or (get-buffer-window buffer t) (selected-window))
        (with-current-buffer buffer
          (let* ((selected (or (vtable-current-object)
                               aspire-mode--selected-resource))
                 (sort-by (and aspire-mode--table
                               (copy-tree (vtable-sort-by aspire-mode--table))))
                 (names (aspire-mode--resource-names session))
                 (inhibit-read-only t)
                 (inhibit-modification-hooks t)
                 table-point)
            (when (markerp aspire-mode--details-start)
              (set-marker aspire-mode--details-start nil))
            (erase-buffer)
            (setq header-line-format nil)
            (aspire-mode--render-summary session)
            (setq aspire-mode--table
                  (make-vtable
                   :columns '((:name "Resource" :width "22%")
                              (:name "Kind" :width "13%")
                              (:name "State" :width "14%")
                              (:name "Health" :width "11%")
                              (:name "Endpoint" :width "30%"))
                   :objects names
                   :getter (lambda (name column table)
                             (aspire-mode--resource-cell
                              session name column table))
                   :sort-by (or sort-by '((0 . ascend)))
                   :use-header-line nil
                   :face 'fixed-pitch
                   :separator-width 2
                   :keymap aspire-mode-resource-list-mode-map))
            (setq aspire-mode--table-width (window-width))
            (setq table-point (point))
            (goto-char (point-max))
            (insert "\n")
            (setq aspire-mode--details-start (copy-marker (point)))
            (setq aspire-mode--selected-resource
                  (if (member selected names) selected (car names)))
            (aspire-mode--render-selection)
            (goto-char table-point)
            (aspire-mode--restore-resource aspire-mode--selected-resource)))))))

(defun aspire-mode--resize-resource-table ()
  "Reflow the current resource table when its window width changes."
  (when-let* ((window (get-buffer-window (current-buffer))))
    (when (and aspire-mode--session
               (not (equal aspire-mode--table-width (window-width window))))
      (aspire-mode--render-status aspire-mode--session))))

(defun aspire-mode--ensure-log-buffer (session resource-name)
  "Return SESSION's log buffer for RESOURCE-NAME, creating it if needed."
  (let* ((buffer-name (format "*aspire-logs:%s/%s*"
                              (aspire-mode--session-name session) resource-name))
         (buffer (get-buffer-create buffer-name)))
    (with-current-buffer buffer
      (unless (derived-mode-p 'aspire-mode-log-mode)
        (aspire-mode-log-mode))
      (setq-local aspire-mode--session session)
      (setq-local aspire-mode--resource-name resource-name)
      (setq-local default-directory (aspire-mode--session-root session))
      (setq header-line-format
            `(:eval
              (format " Aspire: %s   Resource: %s   %s"
                      (aspire-mode--session-name aspire-mode--session)
                      aspire-mode--resource-name
                      (or (when-let* ((resource
                                     (gethash aspire-mode--resource-name
                                              (aspire-mode--session-resources
                                               aspire-mode--session))))
                            (aspire-mode--alist-get "state" resource))
                          "Unknown")))))
    buffer))

(defun aspire-mode--ensure-resource-buffers (session)
  "Ensure SESSION has a stable log buffer for every visible resource."
  (maphash
   (lambda (name _resource)
     (aspire-mode--ensure-log-buffer session name))
   (aspire-mode--session-resources session))
  (aspire-mode--ensure-log-buffer session "all"))

(defun aspire-mode--apply-resource-snapshot (session parsed)
  "Replace SESSION's resources from PARSED snapshot JSON."
  (let ((resources (aspire-mode--alist-get "resources" parsed))
        (table (aspire-mode--session-resources session)))
    (clrhash table)
    (dolist (resource resources)
      (when-let* ((name (aspire-mode--alist-get "displayName" resource)))
        (puthash name resource table)))
    (when-let* ((resource (car resources))
                (dashboard-url
                 (aspire-mode--alist-get "dashboardUrl" resource)))
      (setf (aspire-mode--session-dashboard-url session) dashboard-url))
    (setf (aspire-mode--session-state session) "Running")
    (aspire-mode--ensure-resource-buffers session)
    (aspire-mode--render-status session)))

(defun aspire-mode--apply-resource-update (session parsed)
  "Apply one PARSED resource update to SESSION."
  (cond
   ((aspire-mode--alist-get "resources" parsed)
    (aspire-mode--apply-resource-snapshot session parsed))
   ((aspire-mode--alist-get "displayName" parsed)
    (let ((name (aspire-mode--alist-get "displayName" parsed)))
      (puthash name parsed (aspire-mode--session-resources session))
      (aspire-mode--ensure-log-buffer session name)
      (aspire-mode--render-status session)))))

(defun aspire-mode--parse-ndjson (session slot chunk consumer)
  "Parse CHUNK of NDJSON for SESSION and send objects to CONSUMER.

SLOT is either `log-fragment' or `status-fragment'."
  (let* ((fragment
          (pcase slot
            ('log-fragment (aspire-mode--session-log-fragment session))
            ('status-fragment (aspire-mode--session-status-fragment session))))
         (text (concat (or fragment "") chunk))
         (start 0))
    (while (string-match "\n" text start)
      (let ((line (string-trim-right (substring text start (match-beginning 0))
                                     "\r")))
        (setq start (match-end 0))
        (unless (string-empty-p line)
          (condition-case error-data
              (funcall consumer session (aspire-mode--json-read line))
            (json-parse-error
             (message "Aspire: ignored malformed JSON: %s"
                      (error-message-string error-data)))))))
    (let ((remaining (substring text start)))
      (pcase slot
        ('log-fragment
         (setf (aspire-mode--session-log-fragment session) remaining))
        ('status-fragment
         (setf (aspire-mode--session-status-fragment session) remaining))))))

(defun aspire-mode--visible-at-end-windows (buffer)
  "Return windows displaying BUFFER whose points are at its end."
  (seq-filter
   (lambda (window)
     (= (window-point window) (point-max)))
   (get-buffer-window-list buffer nil t)))

(defun aspire-mode--trim-log-buffer ()
  "Trim the current Aspire log buffer according to customization."
  (when (and aspire-mode-maximum-buffer-lines
             (> (cl-incf aspire-mode--trim-counter) 100))
    (setq aspire-mode--trim-counter 0)
    (let ((line-count (line-number-at-pos (point-max))))
      (when (> line-count aspire-mode-maximum-buffer-lines)
        (save-excursion
          (goto-char (point-min))
          (forward-line (- line-count aspire-mode-maximum-buffer-lines))
          (delete-region (point-min) (point)))))))

(defun aspire-mode--insert-log-line (buffer prefix content errorp)
  "Insert one log line in BUFFER.

PREFIX is prepended, CONTENT is ANSI-colored, and ERRORP selects an error face."
  (when (buffer-live-p buffer)
    (with-current-buffer buffer
      (let* ((windows-at-end (and aspire-mode--follow-output
                                  (aspire-mode--visible-at-end-windows buffer)))
             (point-at-end (and aspire-mode--follow-output
                                (= (point) (point-max))))
             (inhibit-read-only t)
             (start (point-max)))
        (save-excursion
          (goto-char (point-max))
          (when prefix
            (insert (propertize prefix 'face 'aspire-mode-system-face)))
          (insert (ansi-color-apply content))
          (unless (bolp) (insert "\n"))
          (when errorp
            (add-face-text-property start (point-max)
                                    'aspire-mode-error-face t))
          (aspire-mode--trim-log-buffer))
        (when point-at-end (goto-char (point-max)))
        (dolist (window windows-at-end)
          (set-window-point window (point-max)))))))

(defun aspire-mode--consume-log (session parsed)
  "Route one PARSED console-log record into SESSION's buffers."
  (when-let* ((resource (aspire-mode--alist-get "resourceName" parsed))
              (content (aspire-mode--alist-get "content" parsed)))
    (let ((errorp (aspire-mode--alist-get "isError" parsed)))
      (aspire-mode--insert-log-line
       (aspire-mode--ensure-log-buffer session resource)
       nil content errorp)
      (aspire-mode--insert-log-line
       (aspire-mode--ensure-log-buffer session "all")
       (format "[%s] " resource) content errorp))))

(defun aspire-mode--stream-command (session arguments name filter sentinel)
  "Start a streaming Aspire process for SESSION.

ARGUMENTS are CLI arguments, NAME labels the process, FILTER consumes output,
and SENTINEL handles process termination."
  (let* ((stderr
          (get-buffer-create
           (format " *aspire:%s/%s-stderr*"
                   (aspire-mode--session-name session) name)))
         (default-directory (aspire-mode--session-root session))
         (process-environment (aspire-mode--process-environment))
         (command (aspire-mode--base-command session arguments)))
    (with-current-buffer stderr
      (let ((inhibit-read-only t)) (erase-buffer))
      (special-mode)
      (setq-local aspire-mode--session session))
    (make-process
     :name (format "aspire-%s-%s" (aspire-mode--session-name session) name)
     :buffer nil
     :stderr stderr
     :command command
     :connection-type 'pipe
     :coding 'utf-8-unix
     :noquery t
     :filter filter
     :sentinel sentinel)))

(defun aspire-mode--start-log-stream (session)
  "Start SESSION's multiplexed console-log stream if necessary."
  (unless (aspire-mode--process-live-p
           (aspire-mode--session-log-process session))
    (setf (aspire-mode--session-log-fragment session) "")
    (let ((arguments
           (append '("logs" "--follow" "--format" "Json" "--timestamps")
                   (when aspire-mode-initial-log-lines
                     (list "--tail"
                           (number-to-string aspire-mode-initial-log-lines))))))
      (setf
       (aspire-mode--session-log-process session)
       (aspire-mode--stream-command
        session arguments "logs"
        (lambda (_process chunk)
          (aspire-mode--parse-ndjson
           session 'log-fragment chunk #'aspire-mode--consume-log))
        (lambda (process _event)
          (when (memq (process-status process) '(exit signal))
            (setf (aspire-mode--session-log-process session) nil)
            (aspire-mode--insert-log-line
             (aspire-mode--ensure-log-buffer session "all")
             nil "[Aspire console-log stream disconnected]" t)
            (aspire-mode--schedule-reconnect session))))))))

(defun aspire-mode--start-status-stream (session)
  "Start SESSION's resource-state stream if necessary."
  (unless (aspire-mode--process-live-p
           (aspire-mode--session-status-process session))
    (setf (aspire-mode--session-status-fragment session) "")
    (setf
     (aspire-mode--session-status-process session)
     (aspire-mode--stream-command
      session
      (append '("describe" "--follow" "--format" "Json")
              (when aspire-mode-show-hidden-resources
                '("--include-hidden")))
      "status"
      (lambda (_process chunk)
        (aspire-mode--parse-ndjson
         session 'status-fragment chunk #'aspire-mode--apply-resource-update))
      (lambda (process _event)
        (when (memq (process-status process) '(exit signal))
          (setf (aspire-mode--session-status-process session) nil)
          (aspire-mode--schedule-reconnect session)))))))

(defun aspire-mode--start-streams (session)
  "Ensure live status and log streams exist for SESSION."
  (when (equal (aspire-mode--session-state session) "Running")
    (aspire-mode--start-status-stream session)
    (aspire-mode--start-log-stream session)))

(defun aspire-mode--stop-streams (session)
  "Stop SESSION's Emacs-side streaming processes only."
  (when-let* ((timer (aspire-mode--session-reconnect-timer session)))
    (cancel-timer timer)
    (setf (aspire-mode--session-reconnect-timer session) nil))
  (dolist (process (list (aspire-mode--session-log-process session)
                         (aspire-mode--session-status-process session)))
    (when (aspire-mode--process-live-p process)
      (delete-process process)))
  (setf (aspire-mode--session-log-process session) nil
        (aspire-mode--session-status-process session) nil))

(defun aspire-mode--schedule-reconnect (session)
  "Schedule a stream reconnection for SESSION."
  (unless (or (aspire-mode--session-reconnect-timer session)
              (member (aspire-mode--session-state session)
                      '("Disconnected" "Stopped" "Stopping")))
    (setf
     (aspire-mode--session-reconnect-timer session)
     (run-at-time
      aspire-mode-reconnect-delay nil
      (lambda ()
        (setf (aspire-mode--session-reconnect-timer session) nil)
        (aspire-mode-refresh-session session))))))

(defun aspire-mode--refresh-dashboard-url (session)
  "Refresh SESSION's status and dashboard URL from `aspire ps'."
  (aspire-mode--run-capture
   session "ps" '("ps" "--format" "Json")
   (lambda (success stdout _stderr)
     (when success
       (condition-case nil
           (let* ((items (aspire-mode--json-read stdout))
                  (known-apphost (aspire-mode--session-apphost session))
                  (known-origin
                   (aspire-mode--url-origin
                    (aspire-mode--session-dashboard-url session)))
                  (in-scope
                   (seq-filter
                    (lambda (item)
                      (when-let* ((path
                                   (aspire-mode--alist-get "appHostPath" item)))
                        (file-in-directory-p
                         (aspire-mode--canonical-path path)
                         (aspire-mode--session-root session))))
                    items))
                  (target
                   (or
                    (and known-origin
                         (seq-find
                          (lambda (item)
                            (equal
                             (aspire-mode--url-origin
                              (aspire-mode--alist-get "dashboardUrl" item))
                             known-origin))
                          items))
                    (and known-apphost
                         (seq-find
                          (lambda (item)
                            (equal
                             (aspire-mode--canonical-path
                              (aspire-mode--alist-get "appHostPath" item))
                             known-apphost))
                          items))
                    (and (= (length in-scope) 1) (car in-scope))
                    (and (= (length items) 1) (car items)))))
             (when target
               (setf
                (aspire-mode--session-apphost session)
                (aspire-mode--canonical-path
                 (aspire-mode--alist-get "appHostPath" target))
                (aspire-mode--session-dashboard-url session)
                (aspire-mode--alist-get "dashboardUrl" target))
               (aspire-mode--render-status session)))
         (error nil))))))

(defun aspire-mode-refresh-session (session)
  "Refresh SESSION from the running AppHost."
  (interactive (list (aspire-mode--context-session)))
  (unless (or (aspire-mode--apphost-command-running-p session)
              (aspire-mode--process-live-p
               (aspire-mode--session-refresh-process session)))
    (let ((generation (aspire-mode--session-lifecycle-generation session)))
      (setf
       (aspire-mode--session-refresh-process session)
       (aspire-mode--run-capture
        session "describe"
        (append '("describe" "--format" "Json")
                (when aspire-mode-show-hidden-resources '("--include-hidden")))
        (lambda (success stdout stderr)
          (setf (aspire-mode--session-refresh-process session) nil)
          (when (equal generation
                       (aspire-mode--session-lifecycle-generation session))
            (if (and success (not (string-empty-p (string-trim stdout))))
                (condition-case error-data
                    (progn
                      (aspire-mode--apply-resource-snapshot
                       session (aspire-mode--json-read stdout))
                      (aspire-mode--refresh-dashboard-url session)
                      (aspire-mode--start-streams session))
                  (error
                   (setf (aspire-mode--session-state session) "Error")
                   (aspire-mode--render-status session)
                   (message "Aspire: could not parse resource data: %s"
                            (error-message-string error-data))))
              (setf (aspire-mode--session-state session) "Stopped")
              (clrhash (aspire-mode--session-resources session))
              (aspire-mode--stop-streams session)
              (aspire-mode--render-status session)
              (unless (or success (string-empty-p (string-trim stderr)))
                (message "Aspire: AppHost unavailable (%s)"
                         (car (split-string (string-trim stderr)
                                            "\n" t))))))))))))

(defun aspire-mode-refresh ()
  "Refresh the current Aspire session."
  (interactive)
  (aspire-mode-refresh-session (aspire-mode--context-session)))

(defun aspire-mode--resource-at-point (&optional no-prompt)
  "Return the current resource name, optionally without prompting.

When NO-PROMPT is nil and there is no resource at point, ask the user."
  (or aspire-mode--resource-name
      (and (derived-mode-p 'aspire-mode-resource-list-mode)
           (or (vtable-current-object) aspire-mode--selected-resource))
      (unless no-prompt
        (aspire-mode--read-resource (aspire-mode--context-session)))))

(defun aspire-mode--resource-names (session)
  "Return SESSION's resource display names in sorted order."
  (let (names)
    (maphash (lambda (name _resource) (push name names))
             (aspire-mode--session-resources session))
    (sort names #'string-lessp)))

(defun aspire-mode--read-resource (session)
  "Prompt for one of SESSION's resources."
  (let ((names (aspire-mode--resource-names session)))
    (unless names
      (user-error "No resources are available; start or refresh the AppHost"))
    (completing-read "Resource: " names nil t nil nil (car names))))

(defun aspire-mode--get-resource (session resource-name)
  "Return RESOURCE-NAME from SESSION or signal a user error."
  (or (gethash resource-name (aspire-mode--session-resources session))
      (user-error "Unknown Aspire resource: %s" resource-name)))

(defun aspire-mode--enabled-command-p (resource command)
  "Return non-nil when RESOURCE exposes enabled COMMAND."
  (member command (aspire-mode--resource-commands resource t)))

(defun aspire-mode--read-resource-command (resource)
  "Prompt for an enabled command exposed by RESOURCE."
  (let ((commands (sort (aspire-mode--resource-commands resource t)
                        #'string-lessp)))
    (unless commands
      (user-error "This resource exposes no enabled commands"))
    (completing-read "Resource command: " commands nil t)))

(defun aspire-mode--resource-command-argv
    (_session resource-name command arguments)
  "Build argv for RESOURCE-NAME COMMAND with ARGUMENTS."
  (append (list aspire-mode-executable "resource" resource-name command
                "--non-interactive" "--nologo")
          (when arguments (cons "--" arguments))))

(defun aspire-mode--execute-resource-command
    (session resource-name command &optional arguments)
  "Execute RESOURCE-NAME COMMAND with ARGUMENTS in SESSION."
  (let* ((resource (aspire-mode--get-resource session resource-name)))
    (unless (aspire-mode--enabled-command-p resource command)
      (user-error "%s does not currently expose enabled command %s"
                  resource-name command))
    (aspire-mode--run-visible
     session (format "%s %s" resource-name command) nil
     (lambda (_success)
       (run-at-time 0.35 nil #'aspire-mode-refresh-session session))
     (aspire-mode--resource-command-argv
      session resource-name command arguments)
     (aspire-mode--resource-command-buffer session resource-name))))

(defun aspire-mode-execute-resource-command (&optional force-arguments)
  "Choose and execute any command advertised by an Aspire resource.

Standard lifecycle commands run immediately.  For custom commands, or with
prefix FORCE-ARGUMENTS, prompt only for the command-specific argument string;
the Aspire command itself never has to be typed."
  (interactive "P")
  (let* ((session (aspire-mode--context-session))
         (resource-name (aspire-mode--resource-at-point))
         (resource (aspire-mode--get-resource session resource-name))
         (command (aspire-mode--read-resource-command resource))
         (arguments
          (when (or force-arguments
                    (not (member command aspire-mode--standard-resource-commands)))
            (let ((text
                   (read-string
                    (format "Arguments for %s (blank for none): " command))))
              (unless (string-empty-p text)
                (split-string-and-unquote text))))))
    (aspire-mode--execute-resource-command
     session resource-name command arguments)))

(defun aspire-mode--execute-standard-resource-command (command)
  "Execute standard resource COMMAND in the current context."
  (let ((session (aspire-mode--context-session))
        (resource-name (aspire-mode--resource-at-point)))
    (aspire-mode--execute-resource-command session resource-name command)))

(defun aspire-mode-restart-resource ()
  "Restart the current Aspire resource without rebuilding it."
  (interactive)
  (aspire-mode--execute-standard-resource-command "restart"))

(defun aspire-mode-rebuild-resource ()
  "Rebuild and restart the current Aspire resource."
  (interactive)
  (aspire-mode--execute-standard-resource-command "rebuild"))

(defun aspire-mode-stop-resource ()
  "Stop the current Aspire resource."
  (interactive)
  (aspire-mode--execute-standard-resource-command "stop"))

(defun aspire-mode-start-resource ()
  "Start the current Aspire resource."
  (interactive)
  (aspire-mode--execute-standard-resource-command "start"))

(defun aspire-mode-toggle-resource ()
  "Start or stop the current Aspire resource according to its available command."
  (interactive)
  (let* ((session (aspire-mode--context-session))
         (name (aspire-mode--resource-at-point))
         (resource (aspire-mode--get-resource session name)))
    (cond
     ((aspire-mode--enabled-command-p resource "start")
      (aspire-mode--execute-resource-command session name "start"))
     ((aspire-mode--enabled-command-p resource "stop")
      (aspire-mode--execute-resource-command session name "stop"))
     (t (user-error "%s cannot currently be started or stopped" name)))))

(defun aspire-mode--show-log-buffer (buffer)
  "Show BUFFER below the resource table, or replace the current log view."
  (cond
   ((derived-mode-p 'aspire-mode-log-mode)
    (switch-to-buffer buffer))
   ((derived-mode-p 'aspire-mode-resource-list-mode)
    (let ((display-buffer-overriding-action
           '((display-buffer-reuse-mode-window
              display-buffer-below-selected
              display-buffer-pop-up-window)
             (mode . aspire-mode-log-mode)
             (inhibit-same-window . t)
             (reusable-frames . nil))))
      (pop-to-buffer buffer)))
   (t (pop-to-buffer buffer))))

(defun aspire-mode-view-logs ()
  "Visit the current Aspire resource's persistent console-log buffer."
  (interactive)
  (let ((session (aspire-mode--context-session))
        (resource (aspire-mode--resource-at-point)))
    (aspire-mode--show-log-buffer
     (aspire-mode--ensure-log-buffer session resource))))

(defun aspire-mode-view-all-logs ()
  "Visit the current session's multiplexed console-log buffer."
  (interactive)
  (let ((session (aspire-mode--context-session)))
    (aspire-mode--show-log-buffer
     (aspire-mode--ensure-log-buffer session "all"))))

(defun aspire-mode-open-resources ()
  "Return to the current Aspire session's resource table."
  (interactive)
  (pop-to-buffer (aspire-mode--status-buffer
                  (aspire-mode--context-session))))

(defun aspire-mode--clear-session-logs (session)
  "Clear every console-log buffer belonging to SESSION."
  (dolist (buffer (buffer-list))
    (when (and (buffer-live-p buffer)
               (eq (buffer-local-value 'aspire-mode--session buffer) session))
      (with-current-buffer buffer
        (when (derived-mode-p 'aspire-mode-log-mode)
          (let ((inhibit-read-only t))
            (erase-buffer))
          (setq aspire-mode--trim-counter 0))))))

(defun aspire-mode-clear-log ()
  "Clear the current Aspire log buffer."
  (interactive)
  (unless (derived-mode-p 'aspire-mode-log-mode)
    (user-error "This is not an Aspire log buffer"))
  (let ((inhibit-read-only t))
    (erase-buffer))
  (message "Aspire log buffer cleared"))

(defun aspire-mode-toggle-follow ()
  "Toggle automatic scrolling in the current Aspire log buffer."
  (interactive)
  (unless (derived-mode-p 'aspire-mode-log-mode)
    (user-error "This is not an Aspire log buffer"))
  (setq aspire-mode--follow-output (not aspire-mode--follow-output))
  (when aspire-mode--follow-output (goto-char (point-max)))
  (message "Aspire log following %s"
           (if aspire-mode--follow-output "enabled" "disabled")))

(defun aspire-mode--safe-resource-details (resource)
  "Return a safe, useful subset of RESOURCE for display.

The environment object is intentionally excluded because AppHost-provided
environment values can include credentials and telemetry API keys."
  (let ((keys '("displayName" "name" "resourceType" "state" "healthStatus"
                "source" "creationTimestamp" "startTimestamp" "stopTimestamp"
                "dashboardUrl" "relationships" "urls" "volumes"
                "healthReports" "commands"))
        result)
    (dolist (key keys)
      (when-let* ((value (aspire-mode--alist-get key resource)))
        (push (cons key value) result)))
    (when-let* ((properties (aspire-mode--alist-get "properties" resource)))
      (let (safe-properties)
        (dolist (entry properties)
          (when (member (aspire-mode--key-string (car entry))
                        '("executable.pid" "executable.path" "executable.workDir"
                          "project.path" "project.launchProfile"
                          "resource.parentName"))
            (push (cons (aspire-mode--key-string (car entry)) (cdr entry))
                  safe-properties)))
        (when safe-properties
          (push (cons "properties" (nreverse safe-properties)) result))))
    (nreverse result)))

(defun aspire-mode-show-resource-details ()
  "Display safe details for the current Aspire resource."
  (interactive)
  (let* ((session (aspire-mode--context-session))
         (name (aspire-mode--resource-at-point))
         (resource (aspire-mode--get-resource session name))
         (buffer
          (get-buffer-create
           (aspire-mode--buffer-name session (format "%s-details" name)))))
    (with-current-buffer buffer
      (let ((inhibit-read-only t))
        (erase-buffer)
        (insert (format "Aspire resource: %s\n\n" name))
        (pp (aspire-mode--safe-resource-details resource) (current-buffer)))
      (special-mode)
      (setq-local aspire-mode--session session)
      (setq-local aspire-mode--resource-name name)
      (setq-local default-directory (aspire-mode--session-root session)))
    (pop-to-buffer buffer)))

(defun aspire-mode-open-endpoint ()
  "Open an endpoint belonging to the current Aspire resource."
  (interactive)
  (let* ((session (aspire-mode--context-session))
         (name (aspire-mode--resource-at-point))
         (resource (aspire-mode--get-resource session name))
         (urls (aspire-mode--alist-get "urls" resource))
         (choices
          (mapcar
           (lambda (entry)
             (let ((label (aspire-mode--alist-get "name" entry))
                   (url (aspire-mode--alist-get "url" entry)))
               (cons (format "%s — %s" label url) url)))
           urls)))
    (unless choices (user-error "%s exposes no endpoint" name))
    (browse-url
     (cdr (assoc
           (if (= (length choices) 1)
               (caar choices)
             (completing-read "Endpoint: " choices nil t))
           choices)))))

(defun aspire-mode-open-source ()
  "Visit the project source belonging to the current Aspire resource."
  (interactive)
  (let* ((session (aspire-mode--context-session))
         (name (aspire-mode--resource-at-point))
         (resource (aspire-mode--get-resource session name))
         (properties (aspire-mode--alist-get "properties" resource))
         (path (or (aspire-mode--alist-get "project.path" properties)
                   (aspire-mode--alist-get "executable.workDir" properties))))
    (unless path (user-error "%s has no local source path" name))
    (if (file-directory-p path)
        (dired path)
      (find-file path))))

(defun aspire-mode-open-dashboard ()
  "Open the current Aspire session's web dashboard."
  (interactive)
  (let* ((session (aspire-mode--context-session))
         (url (aspire-mode--session-dashboard-url session)))
    (unless url
      (user-error "Dashboard URL is not known; refresh the session first"))
    (browse-url url)))

(defun aspire-mode--start-apphost (session)
  "Start SESSION's AppHost as a detached Aspire process."
  (aspire-mode--prepare-javascript-toolchain)
  (let ((process
         (aspire-mode--run-visible
          session "AppHost start" nil
          (lambda (success)
            (if success
                (run-at-time 0.5 nil #'aspire-mode-refresh-session session)
              (setf (aspire-mode--session-state session) "Error")
              (aspire-mode--render-status session)))
          (aspire-mode--base-command
           session '("start" "--format" "Json")))))
    (aspire-mode--clear-session-logs session)
    (setf (aspire-mode--session-state session) "Starting")
    (aspire-mode--invalidate-refresh session)
    (aspire-mode--render-status session)
    process))

(defun aspire-mode--restart-apphost (session)
  "Stop SESSION's AppHost, then start it again."
  (aspire-mode--stop-apphost
   session
   (lambda (success)
     (when success
       (aspire-mode--start-apphost session)))))

(defun aspire-mode-start-apphost ()
  "Start the current AppHost, or restart it if already running."
  (interactive)
  (let ((session (aspire-mode--context-session)))
    (if (equal (aspire-mode--session-state session) "Running")
        (aspire-mode--restart-apphost session)
      (aspire-mode--start-apphost session))))

(defun aspire-mode--stop-apphost (session callback)
  "Stop SESSION's AppHost and invoke CALLBACK with success.

When CALLBACK is non-nil, it starts the AppHost again without displaying an
intermediate Stopped state."
  (let ((process
         (aspire-mode--run-visible
          session "AppHost stop" '("stop")
          (lambda (success)
            (if success
                (progn
                  (clrhash (aspire-mode--session-resources session))
                  (if callback
                      (funcall callback t)
                    (setf (aspire-mode--session-state session) "Stopped")
                    (aspire-mode--render-status session)))
              (setf (aspire-mode--session-state session) "Error")
              (aspire-mode--render-status session)
              (when callback (funcall callback nil)))))))
    (setf (aspire-mode--session-state session) "Stopping")
    (aspire-mode--invalidate-refresh session)
    (aspire-mode--render-status session)
    (aspire-mode--stop-streams session)
    process))

(defun aspire-mode-stop-apphost ()
  "Stop the current AppHost without confirmation."
  (interactive)
  (aspire-mode--stop-apphost (aspire-mode--context-session) nil))

(defun aspire-mode-restart-apphost ()
  "Stop and start the current AppHost."
  (interactive)
  (let ((session (aspire-mode--context-session)))
    (when (or (not aspire-mode-confirm-apphost-stop)
              (yes-or-no-p
               (format "Restart AppHost %s? "
                       (aspire-mode--session-name session))))
      (aspire-mode--restart-apphost session))))

(defun aspire-mode-disconnect ()
  "Disconnect Emacs streams for the current session without stopping Aspire."
  (interactive)
  (let ((session (aspire-mode--context-session)))
    (setf (aspire-mode--session-state session) "Disconnected")
    (aspire-mode--stop-streams session)
    (aspire-mode--render-status session)
    (message "Disconnected Emacs from Aspire; the AppHost is still running")))

(defun aspire-mode-show-command-output (&optional apphost-wide)
  "Display command output for the current resource or session.
With prefix APPHOST-WIDE, show the session's AppHost-wide output buffer."
  (interactive "P")
  (let* ((session (aspire-mode--context-session))
         (resource (unless apphost-wide (aspire-mode--resource-at-point t))))
    (pop-to-buffer
     (if (and resource (not (equal resource "all")))
         (aspire-mode--resource-command-buffer session resource)
       (aspire-mode--command-buffer session)))))

(defun aspire-mode--observation-resource (session)
  "Return a resource for an observability query in SESSION, allowing all."
  (let* ((current (aspire-mode--resource-at-point t))
         (choices (cons "<all>" (aspire-mode--resource-names session)))
         (choice
          (completing-read "Resource: " choices nil t nil nil
                           (or current "<all>"))))
    (unless (equal choice "<all>") choice)))

(defun aspire-mode--run-observation (kind)
  "Run an Aspire OpenTelemetry query of KIND."
  (let* ((session (aspire-mode--context-session))
         (resource (aspire-mode--observation-resource session))
         (search (read-string "Search (blank for none): "))
         (limit (read-number "Maximum results: " 100))
         (arguments
          (append (list "otel" kind)
                  (when resource (list resource))
                  (list "--format" "Table" "--limit"
                        (number-to-string limit))
                  (unless (string-empty-p search)
                    (list "--search" search)))))
    (aspire-mode--run-visible-and-show
     session (format "otel %s" kind) arguments)))

(defun aspire-mode-structured-logs ()
  "Query structured OpenTelemetry logs through Aspire."
  (interactive)
  (aspire-mode--run-observation "logs"))

(defun aspire-mode-traces ()
  "Query distributed traces through Aspire."
  (interactive)
  (aspire-mode--run-observation "traces"))

(defun aspire-mode-spans ()
  "Query spans through Aspire."
  (interactive)
  (aspire-mode--run-observation "spans"))

(defun aspire-mode-search-console-logs ()
  "Search Aspire console logs for a resource and display the result."
  (interactive)
  (let* ((session (aspire-mode--context-session))
         (resource (aspire-mode--observation-resource session))
         (search (read-string "Console-log search: "))
         (arguments
          (append '("logs")
                  (when resource (list resource))
                  (list "--format" "Table" "--search" search))))
    (aspire-mode--run-visible-and-show
     session "console-log search" arguments)))

(defun aspire-mode-wait ()
  "Wait for an Aspire resource to reach a selected state."
  (interactive)
  (let* ((session (aspire-mode--context-session))
         (resource (aspire-mode--resource-at-point))
         (state
          (completing-read "Wait for: "
                           '("healthy" "up" "down")
                           nil t nil nil "healthy"))
         (timeout (read-number "Timeout seconds: " 120)))
    (aspire-mode--run-visible-and-show
     session (format "wait for %s %s" resource state)
     (list "wait" resource "--status" state
           "--timeout" (number-to-string timeout)))))

(defun aspire-mode-doctor ()
  "Run `aspire doctor' for the current project."
  (interactive)
  (let ((session (aspire-mode--context-session)))
    (aspire-mode--run-visible-and-show
     session "doctor" nil nil
     (aspire-mode--base-command session '("doctor")))))

(defun aspire-mode-restore ()
  "Run `aspire restore' for the current AppHost."
  (interactive)
  (let ((session (aspire-mode--context-session)))
    (aspire-mode--run-visible-and-show session "restore" '("restore"))))

(defun aspire-mode-export (file)
  "Export current Aspire diagnostics to FILE."
  (interactive
   (let ((session (aspire-mode--context-session)))
     (list
      (read-file-name
       "Export diagnostics to: "
       (aspire-mode--session-root session)
       (expand-file-name
        (format "aspire-export-%s.zip"
                (format-time-string "%Y%m%d-%H%M%S"))
        (aspire-mode--session-root session))))))
  (let ((session (aspire-mode--context-session)))
    (aspire-mode--run-visible-and-show
     session "export" (list "export" "--output" (expand-file-name file)))))

(defun aspire-mode-run-cli-command (arguments)
  "Run arbitrary Aspire CLI ARGUMENTS for the current session.

This is an escape hatch for newly introduced Aspire commands.  Normal package
operations do not require typing CLI commands."
  (interactive "sAspire arguments: ")
  (let ((session (aspire-mode--context-session)))
    (aspire-mode--run-visible-and-show
     session "custom command" nil nil
     (aspire-mode--base-command
      session (split-string-and-unquote arguments)))))

(defun aspire-mode-bury-buffer ()
  "Bury the current Aspire buffer without stopping any process."
  (interactive)
  (quit-window nil (selected-window)))

(defun aspire-mode-unload-function ()
  "Disconnect all Emacs-side Aspire processes before unloading the feature."
  (maphash
   (lambda (_key session)
     (setf (aspire-mode--session-state session) "Disconnected")
     (aspire-mode--stop-streams session))
   aspire-mode--sessions)
  (clrhash aspire-mode--sessions)
  t)

(defconst aspire-mode--common-key-bindings
  '(("r" . aspire-mode-restart-resource)
    ("R" . aspire-mode-rebuild-resource)
    ("s" . aspire-mode-toggle-resource)
    ("x" . aspire-mode-execute-resource-command)
    ("d" . aspire-mode-show-resource-details)
    ("o" . aspire-mode-open-endpoint)
    ("D" . aspire-mode-open-dashboard)
    ("g" . aspire-mode-refresh)
    ("S" . aspire-mode-start-apphost)
    ("K" . aspire-mode-stop-apphost)
    ("X" . aspire-mode-restart-apphost)
    ("a" . aspire-mode-dispatch)
    ("?" . aspire-mode-dispatch)
    ("q" . aspire-mode-bury-buffer))
  "Bindings shared by Aspire resource and log buffers.")

(defvar aspire-mode-resource-list-mode-map
  (let ((map (make-sparse-keymap)))
    (set-keymap-parent map special-mode-map)
    (dolist (binding aspire-mode--common-key-bindings)
      (define-key map (kbd (car binding)) (cdr binding)))
    (define-key map (kbd "RET") #'aspire-mode-view-logs)
    (define-key map (kbd "l") #'aspire-mode-view-logs)
    (define-key map (kbd "L") #'aspire-mode-view-all-logs)
    (define-key map (kbd "f") #'aspire-mode-open-source)
    (define-key map (kbd "n") #'next-line)
    (define-key map (kbd "p") #'previous-line)
    map)
  "Keymap for `aspire-mode-resource-list-mode'.")

(define-derived-mode aspire-mode-resource-list-mode special-mode
  "Aspire-Resources"
  "Major mode for an Aspire resource table."
  (setq-local truncate-lines t)
  (setq-local buffer-undo-list t)
  (hl-line-mode 1)
  (add-hook 'post-command-hook #'aspire-mode--update-selection nil t)
  (add-hook 'window-configuration-change-hook
            #'aspire-mode--resize-resource-table nil t))

(defvar aspire-mode-log-mode-map
  (let ((map (make-sparse-keymap)))
    (set-keymap-parent map special-mode-map)
    (dolist (binding aspire-mode--common-key-bindings)
      (define-key map (kbd (car binding)) (cdr binding)))
    (define-key map (kbd "n") #'next-line)
    (define-key map (kbd "p") #'previous-line)
    (define-key map (kbd "f") #'forward-char)
    (define-key map (kbd "b") #'backward-char)
    (define-key map (kbd "F") #'aspire-mode-toggle-follow)
    (define-key map (kbd "c") #'aspire-mode-clear-log)
    (define-key map (kbd "l") #'aspire-mode-open-resources)
    map)
  "Keymap for `aspire-mode-log-mode'.")

;; Doom commonly enables Evil, whose emulation maps take precedence over a
;; major-mode map.  Mirror the viewer bindings there when Evil is available,
;; without making it a package dependency.
(with-eval-after-load 'evil
  (evil-define-key* '(normal motion) aspire-mode-resource-list-mode-map
                    (kbd "n") #'next-line
                    (kbd "p") #'previous-line)
  (evil-define-key* '(normal motion) aspire-mode-log-mode-map
                    (kbd "n") #'next-line
                    (kbd "p") #'previous-line
                    (kbd "f") #'forward-char
                    (kbd "b") #'backward-char))

(defconst aspire-mode--stack-trace-regexp
  " in \\(\\(?:[[:alpha:]]:\\)?[^:\r\n]+\\):line \\([0-9]+\\)\\b"
  "Match .NET source locations, including flattened stack traces.
Start at the literal source-location prefix and stop at the path delimiter
instead of applying general compiler diagnostics to long runtime log lines.")

(define-derived-mode aspire-mode-log-mode special-mode "Aspire-Log"
  "Major mode for live console output from one Aspire resource."
  (setq-local truncate-lines t)
  (setq-local buffer-undo-list t)
  (setq-local aspire-mode--follow-output t)
  (setq-local compilation-error-regexp-alist
              (list (list aspire-mode--stack-trace-regexp 1 2)))
  (compilation-shell-minor-mode 1))

(transient-define-prefix aspire-mode-dispatch ()
  "Dispatch Aspire operations for the current session and resource."
  [["AppHost"
    ("S" "start/restart" aspire-mode-start-apphost)
    ("K" "stop" aspire-mode-stop-apphost)
    ("X" "restart" aspire-mode-restart-apphost)
    ("g" "refresh" aspire-mode-refresh)
    ("D" "dashboard" aspire-mode-open-dashboard)]
   ["Resource"
    ("l" "logs" aspire-mode-view-logs)
    ("L" "all logs" aspire-mode-view-all-logs)
    ("r" "restart" aspire-mode-restart-resource)
    ("R" "rebuild" aspire-mode-rebuild-resource)
    ("s" "start/stop" aspire-mode-toggle-resource)
    ("x" "any command" aspire-mode-execute-resource-command)]
   ["Inspect"
    ("d" "details" aspire-mode-show-resource-details)
    ("o" "endpoint" aspire-mode-open-endpoint)
    ("f" "source" aspire-mode-open-source)
    ("c" "search console" aspire-mode-search-console-logs)
    ("w" "wait" aspire-mode-wait)]
   ["Telemetry"
    ("t l" "structured logs" aspire-mode-structured-logs)
    ("t t" "traces" aspire-mode-traces)
    ("t s" "spans" aspire-mode-spans)]
   ["Tools"
    ("!" "command output" aspire-mode-show-command-output)
    ("e" "export" aspire-mode-export)
    ("v" "doctor" aspire-mode-doctor)
    ("u" "restore" aspire-mode-restore)
    (":" "CLI escape hatch" aspire-mode-run-cli-command)
    ("Q" "disconnect Emacs" aspire-mode-disconnect)]])

;;;###autoload
(defun aspire-mode (&optional directory)
  "Open the Aspire resource UI for DIRECTORY's AppHost.

Interactively, a prefix argument prompts for DIRECTORY."
  (interactive
   (list (when current-prefix-arg
           (read-directory-name "Aspire project directory: "
                                default-directory nil t))))
  (unless (executable-find aspire-mode-executable)
    (user-error "Cannot find Aspire executable: %s" aspire-mode-executable))
  (let ((session (aspire-mode--session-for-directory directory)))
    (pop-to-buffer (aspire-mode--status-buffer session))
    (aspire-mode--render-status session)
    (aspire-mode-refresh-session session)))

(provide 'aspire-mode)

;;; aspire-mode.el ends here
