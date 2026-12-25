;;; auto-sudoedit.el --- Auto sudo edit by tramp -*- lexical-binding: t -*-

;; Author: ncaq <ncaq@ncaq.net>
;; Version: 1.1.2
;; Package-Requires: ((emacs "26.1")(f "0.19.0"))
;; URL: https://github.com/ncaq/auto-sudoedit

;;; Commentary:

;; when find-file-hook and dired-mode-hook, and current path not writable
;; re-open tramp sudo edit automatic

;;; Code:

(require 'dired)
(require 'f)
(require 'recentf)
(require 'subr-x)
(require 'tramp)
(require 'tramp-sh)

(defcustom auto-sudoedit-ask nil
  "Ask for user confirmation when reopening?"
  :group 'auto-sudoedit
  :type 'boolean)

(defun auto-sudoedit-path (curr-path)
  "To convert path to tramp using sudo path.
Argument CURR-PATH is current path.
The result is a cons cell in the format \\='(USER . TRAMP-PATH).
USER is nil, when we cannot open via sudo."
  ;; trampのpathに変換します
  (let* ((file-owner (auto-sudoedit-file-owner curr-path))
         (tramp-path
          (if (tramp-tramp-file-p curr-path)
              (auto-sudoedit-path-from-tramp-ssh-like curr-path file-owner)
            (concat "/sudo::" curr-path))))
    (if (and
         ;; We must know the file owner's login name
         ;; If we can't, we don't know which user to sudo as
         file-owner
         ;; The file owner must be different from our current user so that the sudo makes sense
         (not (string= file-owner (auto-sudoedit-current-user curr-path)))
         ;; For local files, the file must be writable by its owner,
         ;; otherwise sudo cannot help (e.g. read-only files on NixOS /nix/store)
         ;; Skip this check for tramp paths to avoid triggering a remote connection
         (or (tramp-tramp-file-p curr-path) (auto-sudoedit-owner-writable-p curr-path))
         ;; 変換前のパスと同じでなく(2回めの変換はしない)
         (not (equal curr-path tramp-path)))
        (cons file-owner tramp-path)
      (cons nil curr-path))))

(defun auto-sudoedit-file-owner (path)
  "Determine the login name of the user PATH belongs to."
  (file-attribute-user-id (file-attributes path 'string)))

(defun auto-sudoedit-current-user (path)
  "Determine the user name visiting PATH.  E.g. local Emacs user or ssh login."
  (if (tramp-tramp-file-p path)
      ;; We can't just go by the user in the tramp filename, because it may have been omitted
      (tramp-get-remote-uid (tramp-dissect-file-name path) 'string)
    (user-login-name)))

(defun auto-sudoedit-owner-writable-p (path)
  "Check if the owner of PATH has write permission.
If the file modes cannot be determined, assume writable."
  (let ((modes (file-modes path)))
    (or (null modes) (not (zerop (logand modes #o200))))))

(defun auto-sudoedit-hop-method (file-name)
  "Return the method to reach the host of FILE-NAME as a hop of a multi-hop.
FILE-NAME is a dissected tramp file name.
A hop only logs in to the host, and never copies a file.
The methods that copy files out-of-band (e.g. scp, rsync) log in with ssh,
so ssh replaces them.
The sftp method of GVFS and the sshfs method don't log in to a shell and can't be a hop,
but they reach the same host as ssh does, so ssh replaces them too."
  (let ((method (tramp-file-name-method file-name)))
    (if (or (and (tramp-get-method-parameter file-name 'tramp-copy-program)
                 (equal (tramp-get-method-parameter file-name 'tramp-login-program) "ssh"))
            (member method '("sftp" "sshfs")))
        "ssh"
      method)))

(defun auto-sudoedit-hop (file-name)
  "Return the hop string that reaches the host of FILE-NAME.
FILE-NAME is a dissected tramp file name.
The hops FILE-NAME already has are kept in front of the new one."
  (let ((name
         ;; Let tramp format the user, the domain, the host and the port,
         ;; because it knows the syntax of each of them (e.g. brackets of an IPv6 address).
         (tramp-make-tramp-file-name
          (make-tramp-file-name
           :method (auto-sudoedit-hop-method file-name)
           :user (tramp-file-name-user file-name)
           :domain (tramp-file-name-domain file-name)
           :host (tramp-file-name-host file-name)
           :port (tramp-file-name-port file-name)
           :localname ""))))
    (concat
     (or (tramp-file-name-hop file-name) "")
     (string-remove-suffix tramp-postfix-host-format (string-remove-prefix tramp-prefix-format name))
     tramp-postfix-hop-format)))

(defun auto-sudoedit-path-from-tramp-ssh-like (curr-path new-user)
  "Argument CURR-PATH is tramp path(that use protocols such as ssh).
NEW-USER is the user for sudo."
  (let* ((file-name (tramp-dissect-file-name curr-path))
         (method (tramp-file-name-method file-name)))
    ;; 最終メソッドがsudoである場合それ以上の変換は無意味なので行わない。
    (if (equal method "sudo")
        curr-path
      ;; Since Emacs 29.2, tramp omits the hop from the name it makes
      ;; unless `tramp-show-ad-hoc-proxies' is non-nil,
      ;; and registers the hop in `tramp-default-proxies-alist' instead.
      ;; We don't force the hop into the name here,
      ;; because Emacs rebuilds the name with that option when it visits the file,
      ;; so the hop wouldn't survive in the buffer anyway.
      (tramp-make-tramp-file-name
       (make-tramp-file-name
        :method "sudo"
        ;; The domain qualifies the user who logs in to the host, so it stays in the hop only.
        ;; NEW-USER is a login name on the host itself.
        :user new-user
        :host (tramp-file-name-host file-name)
        :port (tramp-file-name-port file-name)
        :localname (tramp-file-name-localname file-name)
        :hop (auto-sudoedit-hop file-name))))))

(defun auto-sudoedit-current-path ()
  "Current path file or dir."
  (or (buffer-file-name) list-buffers-directory))

(defun auto-sudoedit-sudoedit (curr-path)
  "Open sudoedit.  Argument CURR-PATH is path."
  (interactive (list (auto-sudoedit-current-path)))
  (find-file (cdr (auto-sudoedit-path curr-path))))

(defun auto-sudoedit ()
  "`auto-sudoedit' hook for `find-file'.
Reopen the buffer via tramp with sudo method."
  (let* ((curr-path (auto-sudoedit-current-path))
         (remote-info (auto-sudoedit-path curr-path))
         (user (car remote-info))
         (tramp-path (cdr remote-info)))
    (when (and curr-path
               user tramp-path (not (and (tramp-tramp-file-p curr-path) (tramp-sh-handle-file-writable-p curr-path)))
               (or (not auto-sudoedit-ask)
                   (y-or-n-p (format "This buffer belongs to user %s.  Reopen this buffer as user %s? " user user))))
      ;; We have to tell emacs that this buffer now visits another file (actually the same one, just via tramp sudo)
      ;; We have to do things differently for normal files and for dired
      (when buffer-file-name
        (set-visited-file-name tramp-path t))
      (when dired-directory
        ;; Remove the buffer as displaying the old directory path in dired's active buffer list
        (dired-unadvertise dired-directory)
        (setq list-buffers-directory tramp-path)
        (setq dired-directory tramp-path)
        (setq default-directory tramp-path)
        ;; Insert the new directory path in dired's active buffer list
        (dired-advertise))
      ;; Remove the old filename from the recentf-list
      ;; TODO: Is this a good idea? Could this break something?
      (when (string= (car recentf-list) curr-path)
        (pop recentf-list))
      ;; We have changed the way emacs edits the file
      ;; Therefore we have to reinitialize the buffer (read-only, etc.)
      ;; Also the file may have not been readable before
      ;; Revert buffer fixes this for us.
      ;; Use the arguments to prevent user confirmation
      ;; (There are no changes that could be discarded in the buffer anyways, it was just opened)
      (revert-buffer t t))))

;;;###autoload
(define-minor-mode auto-sudoedit-mode
  "When sudo is required, it automatically reopens in tramp."
  :group 'auto-sudoedit
  :global t
  :init-value 0
  :lighter
  " ASE"
  (if auto-sudoedit-mode
      (progn
        (add-hook 'find-file-hook #'auto-sudoedit)
        (add-hook 'dired-mode-hook #'auto-sudoedit))
    (remove-hook 'find-file-hook #'auto-sudoedit)
    (remove-hook 'dired-mode-hook #'auto-sudoedit)))

(provide 'auto-sudoedit)

;; Local Variables:
;; fill-column: 120
;; End:
;;; auto-sudoedit.el ends here
