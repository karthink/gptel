;;; gptel-session-id.el --- Session ids for gptel chats -*- lexical-binding: t; -*-

;;; Commentary:

;; `gptel-session-id' returns a session id for a gptel chat buffer.
;;
;; A chat visiting a file keeps its id in `gptel-session-store', a single
;; file that maps each file's truename to its id, so the id survives
;; restarts and nothing is written into the chat file itself.  Chats
;; without a file keep the id in memory only.
;;
;; Backends that need session affinity call `gptel-session-id'.

;;; Code:

(defgroup gptel-session nil
  "Session ids for gptel chats."
  :group 'gptel)

(defcustom gptel-session-store
  (let ((cache (getenv "XDG_CACHE_HOME")))
    (if cache
        (expand-file-name "emacs/gptel-session-ids.eld" cache)
      (locate-user-emacs-file "gptel-session-ids.eld")))
  "File that maps chat file truenames to their gptel session ids.

Defaults to $XDG_CACHE_HOME/emacs/gptel-session-ids.eld when
XDG_CACHE_HOME is set, otherwise to gptel-session-ids.eld in the Emacs
directory."
  :type 'file
  :group 'gptel-session)

(defvar-local gptel-session--buffer-id nil
  "Session id of a chat buffer that is not visiting a file.")

(defun gptel-session--new-id ()
  "Return a new random session id."
  (format "%x" (random most-positive-fixnum)))

(defun gptel-session--read-store ()
  "Return the alist stored in `gptel-session-store', or nil if none exists."
  (when (file-exists-p gptel-session-store)
    (with-temp-buffer
      (insert-file-contents gptel-session-store)
      (read (current-buffer)))))

(defun gptel-session--write-store (alist)
  "Write ALIST to `gptel-session-store'."
  (make-directory (file-name-directory gptel-session-store) t)
  (with-temp-file gptel-session-store
    (prin1 alist (current-buffer))))

(defun gptel-session-id (&optional buffer)
  "Return the session id of the chat in BUFFER (default: current buffer).

A buffer visiting a file gets an id stored in `gptel-session-store' and
reused on later calls, including after a restart.  Other buffers keep
the id in memory only.  The id is created on first use."
  (with-current-buffer (or buffer (current-buffer))
    (if-let* ((file (buffer-file-name)))
        (let* ((key (file-truename file))
               (store (gptel-session--read-store)))
          (or (cdr (assoc key store))
              (let ((id (gptel-session--new-id)))
                (gptel-session--write-store (cons (cons key id) store))
                id)))
      (or gptel-session--buffer-id
          (setq gptel-session--buffer-id (gptel-session--new-id))))))

(provide 'gptel-session-id)
;;; gptel-session-id.el ends here
