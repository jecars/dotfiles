;;; eglot-lens.el --- CodeLens for Eglot -*- lexical-binding: t; -*-

;; Based on eglot-codelens by Zxsh Chen (GPL-3.0-or-later).
;; This file is free software: you can redistribute it and/or modify it
;; under the terms of the GNU General Public License, version 3 or later.

;;; Commentary:

;; A small, standalone CodeLens mode.  A document has one fetch snapshot,
;; one overlay per line, and a bounded pool of concurrent resolve requests.
;; Failed requests refetch a fresh snapshot at most a few times.  No advice
;; or server-specific hooks are needed.

;;; Code:

(require 'cl-lib)
(require 'eglot)
(require 'jsonrpc)
(require 'pp)
(require 'subr-x)
(require 'xref)
(require 'nerd-icons nil t)

(declare-function nerd-icons-codicon "nerd-icons" (icon-name &rest _args))
(declare-function dape "dape" (config &optional skip-compile))
(declare-function dape-kill "dape" (conn &optional cb with-disconnect))
(declare-function dape--config "dape" (conn))
(declare-function dape--config-eval-1 "dape" (config &optional skip-functions skip-interactive))
(defvar dape-configs)

(defgroup eglot-lens nil
  "CodeLens for Eglot."
  :group 'eglot
  :prefix "eglot-lens-")

(defcustom eglot-lens-position 'right
  "Where to show CodeLens labels.
`right' uses the declaration's screen row without inserting a row.
`above' shows a separate row, like the original eglot-codelens."
  :type '(choice (const right) (const above))
  :group 'eglot-lens)

(defcustom eglot-lens-update-delay 0.5
  "Idle seconds after an edit before fetching CodeLens again."
  :type 'number
  :group 'eglot-lens)

(defcustom eglot-lens-max-concurrent-resolves 4
  "Maximum number of CodeLens resolve requests in flight per buffer."
  :type 'integer
  :group 'eglot-lens)

(defcustom eglot-lens-resolve-visible-only t
  "Resolve only CodeLens in displayed windows, then resolve more on scroll.
The full document's CodeLens positions are still fetched and cached."
  :type 'boolean
  :group 'eglot-lens)

(defcustom eglot-lens-max-retries 2
  "Maximum fresh-snapshot retries after request failures per buffer edit."
  :type 'integer
  :group 'eglot-lens)

(defcustom eglot-lens-retry-delay 0.5
  "Seconds to debounce failed CodeLens requests before a fresh fetch."
  :type 'number
  :group 'eglot-lens)

(defcustom eglot-lens-request-timeout 15
  "Seconds before a CodeLens request is treated as failed."
  :type 'number
  :group 'eglot-lens)

(defcustom eglot-lens-client-command-handlers
  nil
  "Handlers for CodeLens commands that must run in the client.
Each key is a command name.  A function value receives the LSP Command
object; a keyword value names a server request whose params are the
command's sole argument.  Register buffer-specific mappings with
`eglot-lens-register-command' or `eglot-lens-register-request'.
Unregistered commands are passed to Eglot for server-side execution."
  :type '(alist :key-type string
                :value-type (choice function symbol))
  :group 'eglot-lens)

(defcustom eglot-lens-action-request-timeout nil
  "Seconds to wait for a CodeLens action's server request.
Nil allows long-running actions to finish.  This is separate from the
short timeout used to fetch and resolve lenses."
  :type '(choice (const :tag "No timeout" nil) number)
  :group 'eglot-lens)

(defface eglot-lens-face
  '((t :inherit font-lock-comment-face :height 0.9))
  "Face used for CodeLens labels."
  :group 'eglot-lens)

(defface eglot-lens-mouse-face
  '((t :inherit highlight))
  "Face used while hovering over CodeLens labels."
  :group 'eglot-lens)

(cl-defstruct (eglot-lens--item (:constructor eglot-lens--make-item))
  lens line state)

(defvar-local eglot-lens-mode nil)
(defvar-local eglot-lens--generation 0)
(defvar-local eglot-lens--tick nil)
(defvar-local eglot-lens--lines-generation nil)
(defvar-local eglot-lens--server nil)
(defvar-local eglot-lens--lines nil)
(defvar-local eglot-lens--overlays nil)
(defvar-local eglot-lens--queue nil)
(defvar-local eglot-lens--in-flight 0)
(defvar-local eglot-lens--update-timer nil)
(defvar-local eglot-lens--retry-timer nil)
(defvar-local eglot-lens--layout-timer nil)
(defvar-local eglot-lens--retry-count 0)
(defvar-local eglot-lens--deleted-newline nil)
(defvar-local eglot-lens--request-server nil)
(defvar-local eglot-lens--server-request-handlers nil)

(cl-defgeneric eglot-lens-provide (server lenses uri)
  "Transform LENSES received from SERVER for URI before display.
Specialize this method for a particular server when needed."
  (:method (_server lenses _uri) lenses))

(defun eglot-lens--cancel-timer (symbol)
  "Cancel buffer-local timer SYMBOL and clear it."
  (when (timerp (symbol-value symbol))
    (cancel-timer (symbol-value symbol)))
  (set symbol nil))

(defun eglot-lens--clear-display ()
  "Delete overlays owned by this buffer's CodeLens mode."
  (when (hash-table-p eglot-lens--overlays)
    (maphash (lambda (_line overlay) (delete-overlay overlay))
             eglot-lens--overlays))
  (setq eglot-lens--lines nil
        eglot-lens--lines-generation nil
        eglot-lens--overlays nil
        eglot-lens--queue nil
        eglot-lens--in-flight 0))

(defun eglot-lens--current-p (generation tick server)
  "Whether GENERATION, TICK and SERVER still identify this snapshot."
  (and eglot-lens-mode
       (= generation eglot-lens--generation)
       (= tick (buffer-chars-modified-tick))
       (eq server eglot-lens--server)
       (eglot-managed-p)
       (eq server (eglot-current-server))))

(defun eglot-lens--title (item)
  "Return the visible text for ITEM."
  (let ((title (plist-get (plist-get (eglot-lens--item-lens item)
                                   :command)
                          :title)))
    (let ((plain (replace-regexp-in-string
                  "[\n\r]+" " "
                  (if (and (stringp title) (not (string-empty-p title)))
                      title
                    (if (eq (eglot-lens--item-state item) 'failed)
                        "Unavailable (refresh)"
                      "Loading...")))))
      (if (featurep 'nerd-icons)
          (replace-regexp-in-string
           "\\$(\\([^)]+\\))"
           (lambda (match)
             (condition-case nil
                 (nerd-icons-codicon
                  (concat "nf-cod-"
                          (replace-regexp-in-string
                           "-" "_" (match-string 1 match))))
               (error match)))
           plain t t)
        plain))))

(defun eglot-lens--register-handler (name handler)
  "Set buffer-local CodeLens command NAME to HANDLER."
  (unless (and (stringp name) (not (string-empty-p name)))
    (user-error "CodeLens command name must be a nonempty string"))
  (setq-local eglot-lens-client-command-handlers
              (cons (cons name handler)
                    (cl-remove name eglot-lens-client-command-handlers
                               :key #'car :test #'equal))))

(defun eglot-lens-register-command (name handler)
  "Handle CodeLens command NAME with HANDLER in the current buffer.
HANDLER receives the LSP Command object.  Registrations are buffer-local;
unregistered commands still use Eglot's normal server-side execution."
  (unless (functionp handler)
    (user-error "CodeLens command handler must be a function"))
  (eglot-lens--register-handler name handler))

(defun eglot-lens-register-request (name method)
  "Forward CodeLens command NAME to server request METHOD in this buffer.
METHOD is an LSP request keyword, such as `:textDocument/someMethod'.
The command must contain exactly one argument: its request params object."
  (unless (keywordp method)
    (user-error "CodeLens request method must be a keyword"))
  (eglot-lens--register-handler name method))

(defun eglot-lens-register-server-request (method handler)
  "Handle server-to-client request METHOD for the current Eglot server.
METHOD may be an LSP method symbol or keyword.
HANDLER is called with SERVER and a plist of request parameters, and
must return the response synchronously.  It runs in a live buffer that
registered it.  Registrations are server-local; unregistered methods
retain Eglot's usual behavior."
  (unless (symbolp method)
    (user-error "CodeLens server request method must be a symbol"))
  (unless (functionp handler)
    (user-error "CodeLens server request handler must be a function"))
  (when (keywordp method)
    (setq method (intern (substring (symbol-name method) 1))))
  (let ((server (eglot--current-server-or-lose)))
    (unless (eq server eglot-lens--request-server)
      (setq-local eglot-lens--request-server server
                  eglot-lens--server-request-handlers nil))
    (setq-local eglot-lens--server-request-handlers
                (cons (cons method handler)
                      (cl-remove method eglot-lens--server-request-handlers
                                 :key #'car :test #'eq)))))

(defun eglot-lens--dape-attach (configuration pid timeout)
  "Attach Dape CONFIGURATION to PID, waiting up to TIMEOUT seconds.
Return non-nil only after the adapter confirms its attach request."
  (require 'dape)
  (let* ((config (copy-tree
                  (if (symbolp configuration)
                      (alist-get configuration dape-configs)
                    configuration)))
         (done nil)
         (attached nil)
         (connection nil)
         (tap
          (lambda (original conn command args &optional callback)
            (when (and (eq command :initialize)
                       (eql pid (plist-get (dape--config conn) :processId)))
              (setq connection conn))
            (funcall original conn command args
                     (if (and (eq conn connection)
                              (member command '("attach" :attach)))
                         (lambda (body error)
                           (setq done t
                                 attached (null error))
                           (when error
                             (message "CodeLens debugger attach failed: %s" error))
                           (when callback
                             (funcall callback body error)))
                       callback)))))
    (unless config
      (user-error "No Dape configuration for %S" configuration))
    (cl-remf config :program)
    (cl-remf config :stopAtEntry)
    (cl-remf config 'compile)
    (setq config (dape--config-eval-1 config)
          config (plist-put config :request "attach")
          config (plist-put config :processId pid))
    (advice-add 'dape-request :around tap)
    (unwind-protect
        (progn
          (dape config)
          (let ((deadline (+ (float-time) timeout)))
            (while (and connection
                        (not done)
                        (jsonrpc-running-p connection)
                        (< (float-time) deadline))
              (accept-process-output nil 0.1))
            (unless done
              (message "CodeLens debugger attach did not complete")
              (when connection
                (dape-kill connection))))
          attached)
      (advice-remove 'dape-request tap))))

(cl-defun eglot-lens-dape-attach-handler
    (configuration process-id-key result-key &key (timeout 60))
  "Return a server-request handler that attaches Dape CONFIGURATION.
CONFIGURATION names an entry in `dape-configs', or is a Dape config plist.
PROCESS-ID-KEY identifies the PID in request params; RESULT-KEY names
the boolean in the response.  TIMEOUT is the maximum attach wait in
seconds.  Dape is loaded only when the handler is called."
  (unless (and (keywordp process-id-key)
               (keywordp result-key)
               (numberp timeout)
               (> timeout 0))
    (user-error "Invalid CodeLens debugger attach parameters"))
  (lambda (_server params)
    (let ((pid (plist-get params process-id-key)))
      (list result-key
            (if (and (integerp pid)
                     (> pid 0)
                     (condition-case err
                         (eglot-lens--dape-attach configuration pid timeout)
                       (error
                        (message "CodeLens debugger attach failed: %s"
                                 (error-message-string err))
                        nil)
                       (quit nil)))
                t :json-false)))))

(defun eglot-lens-find-references (command)
  "Show xrefs for the URI and LSP position in COMMAND's arguments.
This handles a client-side reference CodeLens using standard LSP positions."
  (let* ((arguments (plist-get command :arguments))
         (valid-arguments (and (or (vectorp arguments) (listp arguments))
                               (>= (length arguments) 2)))
         (uri (and valid-arguments (elt arguments 0)))
         (position (and valid-arguments (elt arguments 1))))
    (unless (and (stringp uri)
                 (equal uri (plist-get (eglot--TextDocumentIdentifier) :uri))
                 (listp position)
                 (natnump (plist-get position :line))
                 (natnump (plist-get position :character)))
      (user-error "CodeLens references have invalid or nonlocal position"))
    (save-excursion
      (save-restriction
        (widen)
        (goto-char (eglot--lsp-position-to-point position))
        (xref-find-references "LSP identifier at point")))))

(defun eglot-lens--show-action-result (title result)
  "Show nonempty CodeLens RESULT for TITLE without interpreting its schema."
  (if (or (null result) (eq result :null) (equal result []))
      (message "CodeLens action finished: %s" title)
    (let ((buffer (generate-new-buffer "*eglot-lens result*")))
      (with-current-buffer buffer
        (let ((inhibit-read-only t))
          (insert title "\n\n" (pp-to-string result))
          (special-mode)))
      (display-buffer buffer))))

(defun eglot-lens--execute-request (method command)
  "Send COMMAND's sole argument to server request METHOD."
  (let* ((arguments (plist-get command :arguments))
         (count (if (or (vectorp arguments) (listp arguments))
                    (length arguments) -1))
         (title (or (plist-get command :title) (symbol-name method))))
    (unless (= count 1)
      (user-error "CodeLens request %s needs exactly one params argument" method))
    (message "Running CodeLens action: %s" title)
    (jsonrpc-async-request
     (eglot--current-server-or-lose) method (elt arguments 0)
     :timeout eglot-lens-action-request-timeout
     :success-fn
     (lambda (result)
       (eglot-lens--show-action-result title result))
     :error-fn
     (lambda (err)
       (message "CodeLens action %s failed: %s"
                title (if (listp err)
                          (or (plist-get err :message) err)
                        err)))
     :timeout-fn
     (lambda () (message "CodeLens action %s timed out" title)))))

(defun eglot-lens--execute (item)
  "Execute ITEM or refresh it if resolution failed."
  (if-let* ((command (plist-get (eglot-lens--item-lens item) :command)))
      (let* ((name (plist-get command :command))
             (handler (cdr (assoc name eglot-lens-client-command-handlers))))
        (cond ((keywordp handler)
               (eglot-lens--execute-request handler command))
              (handler
               (funcall handler command))
              (t
               (eglot-execute (eglot--current-server-or-lose) command))))
    (eglot-lens-refresh)))

(defun eglot-lens--label (item)
  "Return a clickable label for ITEM."
  (let ((map (make-sparse-keymap))
        (buffer (current-buffer))
        (generation eglot-lens--generation))
    (define-key map [mouse-1]
                (lambda ()
                  (interactive)
                  (when (buffer-live-p buffer)
                    (with-current-buffer buffer
                      (if (= generation eglot-lens--generation)
                          (eglot-lens--execute item)
                        (message "CodeLens is updating"))))))
    (propertize (eglot-lens--title item)
                'face 'eglot-lens-face
                'mouse-face 'eglot-lens-mouse-face
                'help-echo "Click to execute CodeLens; unresolved labels refresh"
                'keymap map)))

(defun eglot-lens--fits-right-p (end label-width)
  "Return non-nil if a label of LABEL-WIDTH fits to the right of END."
  (when-let* ((windows (get-buffer-window-list (current-buffer) nil t)))
    (and (cl-every (lambda (window)
                     (= 0 (window-hscroll window)))
                   windows)
         (<= (+ (save-excursion
                  (goto-char end)
                  (current-column))
                label-width 2)
             (apply #'min (mapcar #'window-body-width windows))))))

(defun eglot-lens--display-string (labels)
  "Return LABELS positioned according to `eglot-lens-position'."
  (if (eq eglot-lens-position 'above)
      (concat (make-string (current-indentation) ? ) labels "\n")
    (concat
     ;; A plain space anchors the cursor at the source line's end.  Putting
     ;; the cursor property on the aligned space moves it to the right edge.
     (propertize " " 'cursor t)
     (propertize " " 'display
                 `(space :align-to (- right ,(1+ (string-width labels)))))
     labels)))

(defun eglot-lens--display (line items)
  "Draw ITEMS on one-based LINE."
  (when (and eglot-lens-mode items)
    (save-excursion
      (goto-char (point-min))
      (forward-line (1- line))
      (let* ((begin (line-beginning-position))
             (end (line-end-position))
             (labels (mapconcat #'eglot-lens--label items "  |  "))
             (visible (or (eq eglot-lens-position 'above)
                          (eglot-lens--fits-right-p end (string-width labels))))
             (old (and (hash-table-p eglot-lens--overlays)
                       (gethash line eglot-lens--overlays))))
        (if (not visible)
            (progn
              (when old (delete-overlay old))
              (when (hash-table-p eglot-lens--overlays)
                (remhash line eglot-lens--overlays)))
          ;; Keep the previous resolved label until every replacement on this
          ;; line is ready.  Otherwise each edit flashes it to "Loading...".
          (unless (and old
                       (cl-some (lambda (item)
                                  (memq (eglot-lens--item-state item)
                                        '(pending dormant)))
                                items))
            (let* ((above (eq eglot-lens-position 'above))
                   (position (if above begin end))
                   (overlay (or old (make-overlay position position nil t t)))
                   (string (eglot-lens--display-string labels)))
              (move-overlay overlay position position)
              (overlay-put overlay 'before-string nil)
              (overlay-put overlay 'after-string nil)
              (overlay-put overlay (if above 'before-string 'after-string)
                           string)
              (overlay-put overlay 'eglot-lens t)
              (puthash line overlay eglot-lens--overlays))))))))

(defun eglot-lens--visible-ranges ()
  "Return one-based visible line ranges for all windows of this buffer."
  (delq nil
        (mapcar (lambda (window)
                  (when-let* ((end (window-end window t)))
                    (cons (line-number-at-pos (window-start window) t)
                          (line-number-at-pos end t))))
                (get-buffer-window-list (current-buffer) nil t))))

(defun eglot-lens--redraw (&rest _)
  "Redraw the current buffer after a layout or positioning change."
  (when (and eglot-lens-mode
             (eql eglot-lens--lines-generation eglot-lens--generation)
             (hash-table-p eglot-lens--lines))
    (let ((ranges (eglot-lens--visible-ranges)))
      (maphash (lambda (line items)
                 (when (eglot-lens--visible-line-p line ranges)
                   (eglot-lens--display line items)))
               eglot-lens--lines)
      (eglot-lens--queue-visible ranges))))

(defun eglot-lens--schedule-redraw (&rest _)
  "Redraw after display settles, outside redisplay hooks."
  (when eglot-lens-mode
    (eglot-lens--cancel-timer 'eglot-lens--layout-timer)
    (setq eglot-lens--layout-timer
          (run-with-idle-timer
           0.05 nil
           (lambda (buffer)
             (when (buffer-live-p buffer)
               (with-current-buffer buffer
                 (setq eglot-lens--layout-timer nil)
                 (eglot-lens--redraw))))
           (current-buffer)))))

(defun eglot-lens--visible-line-p (line &optional ranges)
  "Return non-nil when one-based LINE is shown in any window."
  (cl-some (lambda (range)
             (and (<= (car range) line)
                  (<= line (cdr range))))
           (or ranges (eglot-lens--visible-ranges))))

(defun eglot-lens--queue-visible (&optional ranges)
  "Queue newly visible, unresolved CodeLens and fill the resolve pool."
  (when eglot-lens-resolve-visible-only
    (let (new-items)
      (maphash
       (lambda (line items)
         (when (eglot-lens--visible-line-p line ranges)
           (dolist (item items)
             (when (eq (eglot-lens--item-state item) 'dormant)
               (setf (eglot-lens--item-state item) 'pending)
               (push item new-items)))))
       eglot-lens--lines)
      (setq eglot-lens--queue (nconc eglot-lens--queue
                                     (nreverse new-items)))))
  (when (and eglot-lens--server eglot-lens--tick)
    (eglot-lens--drain eglot-lens--generation
                       eglot-lens--tick eglot-lens--server)))

;;;###autoload
(defun eglot-lens-set-position (position)
  "Display CodeLens at POSITION in this buffer, `right' or `above'."
  (interactive
   (list (intern (completing-read "CodeLens position: "
                                  '("right" "above") nil t))))
  (unless (memq position '(right above))
    (user-error "CodeLens position must be right or above"))
  (setq-local eglot-lens-position position)
  (eglot-lens--redraw))

(defun eglot-lens--all-resolved-p ()
  "Return non-nil when every current CodeLens has a command."
  (and (hash-table-p eglot-lens--lines)
       (catch 'unresolved
         (maphash (lambda (_line items)
                    (dolist (item items)
                      (unless (plist-get (eglot-lens--item-lens item)
                                         :command)
                        (throw 'unresolved nil))))
                  eglot-lens--lines)
         t)))

(defun eglot-lens--reuse-overlays (old-overlays)
  "Reindex OLD-OVERLAYS by their current lines after a fresh snapshot."
  (when (hash-table-p old-overlays)
    (maphash
     (lambda (_line overlay)
       (when-let* ((position (overlay-start overlay)))
         (let ((line (line-number-at-pos position t)))
           (if (and (gethash line eglot-lens--lines)
                    (not (gethash line eglot-lens--overlays)))
               (puthash line overlay eglot-lens--overlays)
             (delete-overlay overlay)))))
     old-overlays)))

(defun eglot-lens--install (lenses generation tick server)
  "Install LENSES received for GENERATION, TICK and SERVER."
  (when (eglot-lens--current-p generation tick server)
    (let* ((old-overlays eglot-lens--overlays)
           (resolve-p (eglot-server-capable :codeLensProvider :resolveProvider)))
      (setq eglot-lens--lines (make-hash-table :test 'eql)
            eglot-lens--overlays (make-hash-table :test 'eql)
            eglot-lens--queue nil
            eglot-lens--in-flight 0)
      (dolist (lens (if (vectorp lenses) (append lenses nil) lenses))
        (when-let* ((line (plist-get (plist-get (plist-get lens :range)
                                               :start)
                                      :line))
                    (_ (and (integerp line) (>= line 0))))
          (save-excursion
            (goto-char (point-min))
            (when (= (forward-line line) 0)
              (let* ((number (1+ line))
                     (item (eglot-lens--make-item
                            :lens lens
                            :line number
                            :state (cond ((plist-get lens :command) 'ready)
                                         (resolve-p (if eglot-lens-resolve-visible-only
                                                        'dormant 'pending))
                                         (t 'failed)))))
                (push item (gethash number eglot-lens--lines))
                (when (eq (eglot-lens--item-state item) 'pending)
                  (push item eglot-lens--queue)))))))
      (maphash (lambda (line items)
                 (puthash line (nreverse items) eglot-lens--lines))
               eglot-lens--lines)
      (setq eglot-lens--queue (nreverse eglot-lens--queue))
      ;; Overlays follow their source text across edits.  Reindex surviving
      ;; ones by their current position; discard only removed CodeLens lines.
      (eglot-lens--reuse-overlays old-overlays)
      (setq eglot-lens--lines-generation generation)
      (eglot-lens--redraw)
      (when (and (null eglot-lens--queue)
                 (= eglot-lens--in-flight 0)
                 (eglot-lens--all-resolved-p))
        (setq eglot-lens--retry-count 0)))))

(defun eglot-lens--fail (generation tick server)
  "Retry a failed request for GENERATION, TICK and SERVER."
  (when (eglot-lens--current-p generation tick server)
    (unless (timerp eglot-lens--retry-timer)
      (setq eglot-lens--queue nil)
      (if (< eglot-lens--retry-count eglot-lens-max-retries)
          (progn
            (cl-incf eglot-lens--retry-count)
            (setq eglot-lens--retry-timer
                  (run-at-time
                   eglot-lens-retry-delay nil
                   (lambda (buffer)
                     (when (buffer-live-p buffer)
                       (with-current-buffer buffer
                         (setq eglot-lens--retry-timer nil)
                         (when (eglot-lens--current-p generation tick server)
                           (eglot-lens-refresh)))))
                   (current-buffer))))
        (when (hash-table-p eglot-lens--lines)
          (maphash
           (lambda (line items)
             (dolist (item items)
               (when (and (not (eq (eglot-lens--item-state item) 'dormant))
                          (not (plist-get (eglot-lens--item-lens item)
                                          :command)))
                 (setf (eglot-lens--item-state item) 'failed)))
             (eglot-lens--display line items))
           eglot-lens--lines))))))

(defun eglot-lens--resolved (item response generation tick server)
  "Apply RESPONSE for ITEM, then continue the resolve pool."
  (when (eglot-lens--current-p generation tick server)
    (cl-decf eglot-lens--in-flight)
    (when (and response (not (timerp eglot-lens--retry-timer)))
      (setf (eglot-lens--item-lens item) response
            (eglot-lens--item-state item) 'ready)
      (eglot-lens--display
       (eglot-lens--item-line item)
       (gethash (eglot-lens--item-line item) eglot-lens--lines)))
    (if (plist-get response :command)
        (unless (timerp eglot-lens--retry-timer)
          (eglot-lens--drain generation tick server)
          (when (and (null eglot-lens--queue)
                     (= eglot-lens--in-flight 0)
                     (eglot-lens--all-resolved-p))
            (setq eglot-lens--retry-count 0)))
      (eglot-lens--fail generation tick server))))

(defun eglot-lens--drain (generation tick server)
  "Launch up to the configured number of resolve requests."
  (while (and (eglot-lens--current-p generation tick server)
              (not (timerp eglot-lens--retry-timer))
              eglot-lens--queue
              (< eglot-lens--in-flight
                 (max 1 eglot-lens-max-concurrent-resolves)))
    (let ((item (pop eglot-lens--queue))
          (buffer (current-buffer)))
      (cl-incf eglot-lens--in-flight)
      (jsonrpc-async-request
       server :codeLens/resolve (eglot-lens--item-lens item)
       :timeout eglot-lens-request-timeout
       :success-fn
       (lambda (response)
         (when (buffer-live-p buffer)
           (with-current-buffer buffer
             (eglot-lens--resolved item response generation tick server))))
       :error-fn
       (lambda (_error)
         (when (buffer-live-p buffer)
           (with-current-buffer buffer
             (eglot-lens--resolved item nil generation tick server))))
       :timeout-fn
       (lambda ()
         (when (buffer-live-p buffer)
           (with-current-buffer buffer
             (eglot-lens--resolved item nil generation tick server))))))))

;;;###autoload
(defun eglot-lens-refresh ()
  "Fetch a fresh CodeLens snapshot for the current buffer."
  (interactive)
  (eglot-lens--cancel-timer 'eglot-lens--update-timer)
  (when (and eglot-lens-mode
             (eglot-managed-p)
             (eglot-server-capable :codeLensProvider))
    (let* ((server (eglot-current-server))
           (buffer (current-buffer))
           (generation (cl-incf eglot-lens--generation))
           (tick (buffer-chars-modified-tick)))
      (setq eglot-lens--server server
            eglot-lens--tick tick)
      (jsonrpc-async-request
       server :textDocument/codeLens
       (list :textDocument (eglot--TextDocumentIdentifier))
       :timeout eglot-lens-request-timeout
       :success-fn
       (lambda (lenses)
         (when (buffer-live-p buffer)
           (with-current-buffer buffer
             (eglot-lens--install
              (eglot-lens-provide
               server lenses
               (plist-get (eglot--TextDocumentIdentifier) :uri))
              generation tick server))))
       :error-fn
       (lambda (_error)
         (when (buffer-live-p buffer)
           (with-current-buffer buffer
             (eglot-lens--fail generation tick server))))
       :timeout-fn
       (lambda ()
         (when (buffer-live-p buffer)
           (with-current-buffer buffer
             (eglot-lens--fail generation tick server))))))))

;;;###autoload
(defun eglot-lens-schedule-refresh (&optional delay)
  "Request a fresh CodeLens snapshot after idle DELAY seconds.
Repeated calls coalesce into one fetch."
  (when eglot-lens-mode
    (eglot-lens--cancel-timer 'eglot-lens--update-timer)
    (setq eglot-lens--update-timer
          (run-with-idle-timer
           (or delay 0.1) nil
           (lambda (buffer)
             (when (buffer-live-p buffer)
               (with-current-buffer buffer
                 (setq eglot-lens--update-timer nil)
                 (eglot-lens-refresh))))
           (current-buffer)))))

(defun eglot-lens--before-change (begin end)
  "Remember whether the edit deletes a newline between BEGIN and END."
  (setq eglot-lens--deleted-newline
        (and eglot-lens-mode
             (save-excursion
               (goto-char begin)
               (search-forward "\n" end t)))))

(defun eglot-lens--retire-edited-overlays (begin end)
  "Remove overlays on lines touched by a split or join from BEGIN to END."
  (when (hash-table-p eglot-lens--overlays)
    (save-excursion
      (let ((first (progn (goto-char begin) (line-beginning-position)))
            (last (progn (goto-char end) (line-end-position)))
            removed)
        (maphash
         (lambda (line overlay)
           (when-let* ((position (overlay-start overlay)))
             (when (<= first position last)
               (delete-overlay overlay)
               (push line removed))))
         eglot-lens--overlays)
        (dolist (line removed)
          (remhash line eglot-lens--overlays))))))

(defun eglot-lens--after-change (begin end _old-length)
  "Keep unaffected labels and refetch CodeLens after the edit from BEGIN to END."
  (when eglot-lens-mode
    ;; Character edits leave annotations in place.  Line splits/joins may
    ;; reattach one to the wrong declaration, so retire only nearby overlays.
    (when (or eglot-lens--deleted-newline
              (save-excursion
                (goto-char begin)
                (search-forward "\n" end t)))
      (eglot-lens--retire-edited-overlays begin end))
    (setq eglot-lens--deleted-newline nil)
    (eglot-lens--cancel-timer 'eglot-lens--retry-timer)
    (setq eglot-lens--retry-count 0)
    (cl-incf eglot-lens--generation)
    (eglot-lens-schedule-refresh eglot-lens-update-delay)))

(cl-defmethod eglot-handle-request :around
  ((server eglot-lsp-server) method &rest params)
  "Use a registered handler for METHOD, otherwise delegate to Eglot."
  (if-let* ((registration
             (cl-some
              (lambda (buffer)
                (when (buffer-live-p buffer)
                  (with-current-buffer buffer
                    (when (and (eq eglot-lens--request-server server)
                               (eglot-managed-p)
                               (eq (eglot-current-server) server))
                      (when-let* ((handler
                                   (cdr (assq method
                                              eglot-lens--server-request-handlers))))
                        (cons buffer handler))))))
              (eglot--managed-buffers server))))
      (with-current-buffer (car registration)
        (funcall (cdr registration) server params))
    (cl-call-next-method)))

(cl-defmethod eglot-handle-request
  ((server eglot-lsp-server)
   (_method (eql workspace/codeLens/refresh)) &rest _params)
  "Refresh active CodeLens buffers when SERVER requests it."
  (dolist (buffer (eglot--managed-buffers server))
    (when (buffer-live-p buffer)
      (with-current-buffer buffer
        (eglot-lens-schedule-refresh))))
  nil)

(defun eglot-lens-maybe-enable ()
  "Enable CodeLens only in Eglot-managed buffers with server support."
  (eglot-lens-mode (if (and (eglot-managed-p)
                            (eglot-server-capable :codeLensProvider))
                       1 -1)))

;;;###autoload
(define-minor-mode eglot-lens-mode
  "Display and execute LSP CodeLens using Eglot."
  :group 'eglot-lens
  (if eglot-lens-mode
      (if (and (eglot-managed-p)
               (eglot-server-capable :codeLensProvider))
          (progn
            (add-hook 'before-change-functions #'eglot-lens--before-change nil t)
            (add-hook 'after-change-functions #'eglot-lens--after-change nil t)
            (add-hook 'window-configuration-change-hook
                      #'eglot-lens--schedule-redraw nil t)
            (add-hook 'window-scroll-functions
                      #'eglot-lens--schedule-redraw nil t)
            (eglot-lens-refresh))
        (setq eglot-lens-mode nil))
    (remove-hook 'after-change-functions #'eglot-lens--after-change t)
    (remove-hook 'before-change-functions #'eglot-lens--before-change t)
    (remove-hook 'window-configuration-change-hook
                 #'eglot-lens--schedule-redraw t)
    (remove-hook 'window-scroll-functions #'eglot-lens--schedule-redraw t)
    (eglot-lens--cancel-timer 'eglot-lens--update-timer)
    (eglot-lens--cancel-timer 'eglot-lens--retry-timer)
    (eglot-lens--cancel-timer 'eglot-lens--layout-timer)
    (cl-incf eglot-lens--generation)
    (setq eglot-lens--deleted-newline nil)
    (eglot-lens--clear-display)))

;;;###autoload
(defun eglot-lens-execute-at-line (&optional line)
  "Execute a CodeLens at one-based LINE, defaulting to the current line."
  (interactive)
  (unless (eql eglot-lens--lines-generation eglot-lens--generation)
    (user-error "CodeLens is updating"))
  (let* ((number (or line (line-number-at-pos (point) t)))
         (items (and (hash-table-p eglot-lens--lines)
                     (gethash number eglot-lens--lines))))
    (cond ((null items) (message "No CodeLens on this line"))
          ((null (cdr items)) (eglot-lens--execute (car items)))
          (t
           (let* ((choices (cl-loop for item in items
                                    for index from 1
                                    collect (cons (format "%d. %s" index
                                                          (eglot-lens--title item))
                                                  item)))
                  (choice (completing-read "CodeLens: " choices nil t)))
             (when-let* ((item (cdr (assoc choice choices))))
               (eglot-lens--execute item)))))))

;;;###autoload
(defun eglot-lens-execute-dwim ()
  "Execute the nearest CodeLens on or above the current line."
  (interactive)
  (unless (eql eglot-lens--lines-generation eglot-lens--generation)
    (user-error "CodeLens is updating"))
  (let ((line (line-number-at-pos (point) t)))
    (while (and (> line 0)
                (not (and (hash-table-p eglot-lens--lines)
                          (gethash line eglot-lens--lines))))
      (cl-decf line))
    (if (> line 0)
        (eglot-lens-execute-at-line line)
      (message "No CodeLens above point"))))

(provide 'eglot-lens)

;;; eglot-lens.el ends here
