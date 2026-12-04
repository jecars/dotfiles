;;; eglot-file-watches.el --- Configure Eglot file watching -*- lexical-binding: t; -*-

;;; Commentary:

;; Some language servers dynamically register multiple overlapping file-watch
;; groups.  Eglot normally implements each registration as a separate recursive
;; watch tree, which can duplicate native file descriptors for every project
;; directory.
;;
;; This module retains each registration ID and glob pattern, batches bursts of
;; registrations, and presents their union to Eglot as one synthetic
;; registration.  Relative patterns inside the project are rebased onto the
;; project root so nested watch trees share one native directory traversal.
;;
;; Set `eglot-coalesced-file-watches-modes' to opt selected language servers in.

;;; Code:

(require 'eglot)
(require 'seq)

(defgroup eglot-coalesced-file-watches nil
  "Coalesce overlapping dynamic file-watch registrations in Eglot."
  :group 'eglot)

(defcustom eglot-coalesced-file-watches-modes nil
  "Major modes whose Eglot servers should share overlapping file watches.

An Eglot server is enabled when any major mode it manages appears in this
list.  The empty default keeps this module inactive until explicitly
configured."
  :type '(repeat symbol)
  :group 'eglot-coalesced-file-watches)

(defcustom eglot-coalesced-file-watches-settle-delay 0.5
  "Seconds to wait for a burst of registrations to settle before rebuilding.

Each new registration restarts this timer.  This prevents language servers
that register hundreds of watches during initialization from repeatedly
traversing the entire project."
  :type 'number
  :group 'eglot-coalesced-file-watches)

(defconst eglot-coalesced-file-watches--registration-id
  "eglot-coalesced-file-watches/combined"
  "Synthetic Eglot registration ID used for coalesced watches.")

(defvar eglot-coalesced-file-watches--registrations
  (make-hash-table :test #'eq :weakness 'key)
  "Original file-watch registrations, keyed by Eglot server object.")

(defvar eglot-coalesced-file-watches--timers
  (make-hash-table :test #'eq :weakness 'key)
  "Pending rebuild timers, keyed by Eglot server object.")

(defun eglot-coalesced-file-watches--enabled-p (server)
  "Return non-nil when coalescing is configured for SERVER."
  (and eglot-coalesced-file-watches-modes
       (fboundp 'eglot--major-modes)
       (seq-some
        (lambda (mode)
          (memq mode eglot-coalesced-file-watches-modes))
        (eglot--major-modes server))))

(defun eglot-coalesced-file-watches--registration-table (server)
  "Return the original registration table for SERVER, creating it if needed."
  (or (gethash server eglot-coalesced-file-watches--registrations)
      (let ((registrations (make-hash-table :test #'equal)))
        (puthash server
                 registrations
                 eglot-coalesced-file-watches--registrations)
        registrations)))

(defun eglot-coalesced-file-watches--normalize (server watcher)
  "Return WATCHER normalized for sharing within SERVER, or nil if excluded.

Relative patterns rooted inside the project are rewritten relative to the
project root.  Patterns outside the project retain Eglot's normal behavior."
  (let* ((pattern (plist-get watcher :globPattern))
         (base-uri (and (consp pattern) (plist-get pattern :baseUri)))
         (base-path
          (and base-uri
               (eglot-uri-to-path
                (if (stringp base-uri)
                    base-uri
                  (plist-get base-uri :uri)))))
         (root (project-root (eglot--project server))))
    (cond
     ((or (stringp pattern) (null base-path)) watcher)
     ((or (file-equal-p base-path root)
          (file-in-directory-p base-path root))
      (let* ((normalized (copy-tree watcher))
             (normalized-pattern (plist-get normalized :globPattern))
             (relative-base
              (directory-file-name (file-relative-name base-path root)))
             (relative-pattern (plist-get normalized-pattern :pattern)))
        (plist-put normalized-pattern :baseUri (eglot-path-to-uri root))
        (unless (member relative-base '("" "."))
          (plist-put normalized-pattern
                     :pattern
                     (concat relative-base "/" relative-pattern)))
        normalized))
     (eglot-watch-files-outside-project-root watcher))))

(defun eglot-coalesced-file-watches--merged (server registrations)
  "Return SERVER's unique, normalized watchers from REGISTRATIONS."
  (let ((seen (make-hash-table :test 'equal))
        merged)
    (maphash
     (lambda (_id watchers)
       (seq-doseq (watcher watchers)
         (when-let* ((normalized
                      (eglot-coalesced-file-watches--normalize server watcher)))
           (unless (gethash normalized seen)
             (puthash normalized t seen)
             (push normalized merged)))))
     registrations)
    (vconcat (nreverse merged))))

(defun eglot-coalesced-file-watches--apply (server)
  "Install SERVER's current combined file-watch registration."
  (remhash server eglot-coalesced-file-watches--timers)
  (when (and (fboundp 'jsonrpc-running-p)
             (jsonrpc-running-p server))
    (let* ((registrations
            (gethash server eglot-coalesced-file-watches--registrations))
           (watchers
            (and registrations
                 (eglot-coalesced-file-watches--merged
                  server
                  registrations))))
      (if (seq-empty-p watchers)
          (eglot-unregister-capability
           server
           'workspace/didChangeWatchedFiles
           eglot-coalesced-file-watches--registration-id)
        (eglot-register-capability
         server
         'workspace/didChangeWatchedFiles
         eglot-coalesced-file-watches--registration-id
         :watchers watchers)))))

(defun eglot-coalesced-file-watches--schedule (server)
  "Debounce rebuilding SERVER's combined file-watch registration."
  (when-let* ((timer
               (gethash server eglot-coalesced-file-watches--timers)))
    (cancel-timer timer))
  (puthash
   server
   (run-at-time eglot-coalesced-file-watches-settle-delay
                nil
                #'eglot-coalesced-file-watches--apply
                server)
   eglot-coalesced-file-watches--timers))

(defun eglot-coalesced-file-watches--intercept-p (server method id)
  "Return non-nil when METHOD and ID should be coalesced for SERVER."
  (and (eq method 'workspace/didChangeWatchedFiles)
       (eglot-coalesced-file-watches--enabled-p server)
       (not (equal id eglot-coalesced-file-watches--registration-id))))

(defun eglot-coalesced-file-watches--register-a
    (original server method id &rest params)
  "Coalesce a file-watch registration before calling ORIGINAL.

SERVER, METHOD, ID and PARAMS are the arguments supplied to
`eglot-register-capability'."
  (if (not (eglot-coalesced-file-watches--intercept-p server method id))
      (apply original server method id params)
    (let ((registrations
           (eglot-coalesced-file-watches--registration-table server)))
      (puthash id (plist-get params :watchers) registrations)
      (eglot-coalesced-file-watches--schedule server)
      (list t "OK"))))

(defun eglot-coalesced-file-watches--unregister-a
    (original server method id &rest params)
  "Update the combined watch when unregistering through ORIGINAL.

SERVER, METHOD, ID and PARAMS are the arguments supplied to
`eglot-unregister-capability'."
  (if (not (eglot-coalesced-file-watches--intercept-p server method id))
      (apply original server method id params)
    (let ((registrations
           (gethash server eglot-coalesced-file-watches--registrations)))
      (when registrations
        (remhash id registrations))
      (unless (and registrations
                   (> (hash-table-count registrations) 0))
        (remhash server eglot-coalesced-file-watches--registrations))
      (eglot-coalesced-file-watches--schedule server)
      (list t "OK"))))

(unless (advice-member-p
         #'eglot-coalesced-file-watches--register-a
         #'eglot-register-capability)
  (advice-add #'eglot-register-capability
              :around
              #'eglot-coalesced-file-watches--register-a))

(unless (advice-member-p
         #'eglot-coalesced-file-watches--unregister-a
         #'eglot-unregister-capability)
  (advice-add #'eglot-unregister-capability
              :around
              #'eglot-coalesced-file-watches--unregister-a))

(provide 'eglot-file-watches)

;;; eglot-file-watches.el ends here
