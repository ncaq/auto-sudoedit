;;; auto-sudoedit-test.el --- Tests for auto-sudoedit -*- lexical-binding: t -*-

;;; Commentary:

;; ERT tests for auto-sudoedit.

;;; Code:

(require 'ert)
(require 'auto-sudoedit)

;; This variable doesn't exist before Emacs 29.2.
(defvar tramp-show-ad-hoc-proxies)

(defmacro auto-sudoedit-test-with-hops-shown (&rest body)
  "Evaluate BODY with tramp set to write the hops in the names it makes.
Since Emacs 29.2, tramp omits the hops from the names by default,
and the tests couldn't see which hops the conversion made.
The conversion registers the hops as ad-hoc proxies,
so `tramp-default-proxies-alist' is bound to keep them out of the other tests."
  (declare (indent 0) (debug t))
  `(let ((tramp-show-ad-hoc-proxies t)
         (tramp-default-proxies-alist nil))
     ,@body))

(defun auto-sudoedit-test-convert (path new-user)
  "Convert PATH to the sudo path of NEW-USER, with the hops written in the name."
  (auto-sudoedit-test-with-hops-shown
    (auto-sudoedit-path-from-tramp-ssh-like path new-user)))

(ert-deftest auto-sudoedit-path/local-other-user ()
  "Local path owned by another user should be converted to sudo path."
  (cl-letf (((symbol-function 'auto-sudoedit-file-owner) (lambda (_) "root"))
            ((symbol-function 'auto-sudoedit-current-user) (lambda (_) "ncaq")))
    (let ((result (auto-sudoedit-path "/etc/hosts")))
      (should (equal (car result) "root"))
      (should (equal (cdr result) "/sudo::/etc/hosts")))))

(ert-deftest auto-sudoedit-path/local-same-user ()
  "Local path owned by current user should not be converted."
  (cl-letf (((symbol-function 'auto-sudoedit-file-owner) (lambda (_) "ncaq"))
            ((symbol-function 'auto-sudoedit-current-user) (lambda (_) "ncaq")))
    (let ((result (auto-sudoedit-path "/home/ncaq/file.txt")))
      (should (null (car result)))
      (should (equal (cdr result) "/home/ncaq/file.txt")))))

(ert-deftest auto-sudoedit-path/owner-unknown ()
  "When file owner cannot be determined, should not convert."
  (cl-letf (((symbol-function 'auto-sudoedit-file-owner) (lambda (_) nil))
            ((symbol-function 'auto-sudoedit-current-user) (lambda (_) "ncaq")))
    (let ((result (auto-sudoedit-path "/some/path")))
      (should (null (car result)))
      (should (equal (cdr result) "/some/path")))))

(ert-deftest auto-sudoedit-path/read-only-file-not-converted ()
  "File not writable even by owner (e.g. NixOS /nix/store)
should not be converted to sudo path.
On NixOS, files in /nix/store are read-only (no write permission for anyone).
Sudo cannot help with these files, so converting to a tramp sudo path is pointless."
  (cl-letf (((symbol-function 'auto-sudoedit-file-owner) (lambda (_) "root"))
            ((symbol-function 'auto-sudoedit-current-user) (lambda (_) "ncaq"))
            ;; Simulate a file with mode #o444 (r--r--r--), not writable by anyone
            ((symbol-function 'file-modes) (lambda (_) #o444)))
    (let ((result (auto-sudoedit-path "/nix/store/some-hash-pkg/etc/config")))
      (should (null (car result)))
      (should (equal (cdr result) "/nix/store/some-hash-pkg/etc/config")))))

(ert-deftest auto-sudoedit-path/tramp-skips-owner-writable-check ()
  "For tramp paths, auto-sudoedit-owner-writable-p should NOT be called to avoid triggering a remote connection."
  (let ((called nil))
    (cl-letf (((symbol-function 'auto-sudoedit-file-owner) (lambda (_) "root"))
              ((symbol-function 'auto-sudoedit-current-user) (lambda (_) "ncaq"))
              ((symbol-function 'auto-sudoedit-owner-writable-p)
               (lambda (_)
                 (setq called t)
                 nil)))
      (auto-sudoedit-path "/ssh:host:/etc/hosts")
      (should-not called))))

(ert-deftest auto-sudoedit-path/already-sudo ()
  "Already a sudo tramp path should not be converted again."
  (cl-letf (((symbol-function 'auto-sudoedit-file-owner) (lambda (_) "root"))
            ((symbol-function 'auto-sudoedit-current-user) (lambda (_) "ncaq")))
    (let* ((sudo-path "/sudo::/etc/hosts")
           (result (auto-sudoedit-path sudo-path)))
      ;; auto-sudoedit-path-from-tramp-ssh-like returns curr-path when method is sudo,
      ;; so tramp-path equals curr-path, and the "not equal" check fails.
      (should (null (car result)))
      (should (equal (cdr result) sudo-path)))))

(ert-deftest auto-sudoedit-path/ssh-other-user ()
  "SSH tramp path owned by another user should be converted to sudo."
  (cl-letf (((symbol-function 'auto-sudoedit-file-owner) (lambda (_) "root"))
            ((symbol-function 'auto-sudoedit-current-user) (lambda (_) "ncaq")))
    (let ((result
           (auto-sudoedit-test-with-hops-shown
             (auto-sudoedit-path "/ssh:host:/etc/hosts"))))
      (should (equal (car result) "root"))
      ;; The result should use sudo method for the target path, via the original host.
      (should (equal (cdr result) "/ssh:host|sudo:root@host:/etc/hosts")))))

(ert-deftest auto-sudoedit-path/ssh-same-user ()
  "SSH tramp path owned by current user should not be converted."
  (cl-letf (((symbol-function 'auto-sudoedit-file-owner) (lambda (_) "ncaq"))
            ((symbol-function 'auto-sudoedit-current-user) (lambda (_) "ncaq")))
    (let ((result (auto-sudoedit-path "/ssh:host:/home/ncaq/file")))
      (should (null (car result)))
      (should (equal (cdr result) "/ssh:host:/home/ncaq/file")))))

(ert-deftest auto-sudoedit-path-from-tramp-ssh-like/basic-ssh ()
  "Basic SSH path should be converted to sudo via the SSH hop."
  (should
   (equal
    (auto-sudoedit-test-convert "/ssh:example.com:/etc/hosts" "root")
    "/ssh:example.com|sudo:root@example.com:/etc/hosts")))

(ert-deftest auto-sudoedit-path-from-tramp-ssh-like/ssh-with-user ()
  "SSH path with explicit user should keep the user in the hop."
  (should
   (equal
    (auto-sudoedit-test-convert "/ssh:admin@example.com:/etc/hosts" "root")
    "/ssh:admin@example.com|sudo:root@example.com:/etc/hosts")))

(ert-deftest auto-sudoedit-path-from-tramp-ssh-like/ssh-with-port ()
  "SSH path with port should be converted to sudo preserving the port."
  (should
   (equal
    (auto-sudoedit-test-convert "/ssh:example.com#2222:/etc/hosts" "root")
    "/ssh:example.com#2222|sudo:root@example.com#2222:/etc/hosts")))

(ert-deftest auto-sudoedit-path-from-tramp-ssh-like/ssh-with-domain ()
  "The domain of the login user should be kept in the hop, and not given to the sudo user."
  (should
   (equal
    (auto-sudoedit-test-convert "/ssh:admin%corp@example.com:/etc/hosts" "root")
    "/ssh:admin%corp@example.com|sudo:root@example.com:/etc/hosts")))

(ert-deftest auto-sudoedit-path-from-tramp-ssh-like/ssh-with-ipv6-host ()
  "The brackets of an IPv6 address should be kept in the hop."
  (should (equal (auto-sudoedit-test-convert "/ssh:[::1]:/etc/hosts" "root") "/ssh:[::1]|sudo:root@[::1]:/etc/hosts")))

(ert-deftest auto-sudoedit-path-from-tramp-ssh-like/other-owner ()
  "The sudo user should be the given user, who is not always root."
  (should
   (equal
    (auto-sudoedit-test-convert "/ssh:example.com:/var/lib/postgresql/data" "postgres")
    "/ssh:example.com|sudo:postgres@example.com:/var/lib/postgresql/data")))

(ert-deftest auto-sudoedit-path-from-tramp-ssh-like/already-sudo ()
  "Path with sudo method should be returned as-is."
  (let* ((sudo-path "/sudo:root@localhost:/etc/hosts")
         (result (auto-sudoedit-path-from-tramp-ssh-like sudo-path "root")))
    (should (equal result sudo-path))))

(ert-deftest auto-sudoedit-path-from-tramp-ssh-like/scp-method ()
  "SCP method logs in with SSH, so the hop should use SSH."
  (should
   (equal
    (auto-sudoedit-test-convert "/scp:example.com:/etc/hosts" "root")
    "/ssh:example.com|sudo:root@example.com:/etc/hosts")))

(ert-deftest auto-sudoedit-path-from-tramp-ssh-like/rsync-method ()
  "Rsync method logs in with SSH, so the hop should use SSH."
  (should
   (equal
    (auto-sudoedit-test-convert "/rsync:admin@example.com#2222:/etc/hosts" "root")
    "/ssh:admin@example.com#2222|sudo:root@example.com#2222:/etc/hosts")))

(ert-deftest auto-sudoedit-path-from-tramp-ssh-like/sftp-method ()
  "SFTP method of GVFS can't be a hop, so the hop should use SSH."
  (should
   (equal
    (auto-sudoedit-test-convert "/sftp:example.com:/etc/hosts" "root")
    "/ssh:example.com|sudo:root@example.com:/etc/hosts")))

(ert-deftest auto-sudoedit-path-from-tramp-ssh-like/inline-method-kept ()
  "A method that logs in without SSH should stay as the hop."
  (should
   (equal
    (auto-sudoedit-test-convert "/su:admin@localhost:/etc/hosts" "root")
    "/su:admin@localhost|sudo:root@localhost:/etc/hosts")))

(ert-deftest auto-sudoedit-path-from-tramp-ssh-like/multi-hop ()
  "Multi-hop path should keep all the hops in front of sudo."
  (should
   (equal
    (auto-sudoedit-test-convert "/ssh:jump|ssh:target:/etc/hosts" "root")
    "/ssh:jump|ssh:target|sudo:root@target:/etc/hosts")))

(ert-deftest auto-sudoedit-path-from-tramp-ssh-like/multi-hop-scp ()
  "Only the last method is replaced, and the hops in front of it stay."
  (should
   (equal
    (auto-sudoedit-test-convert "/ssh:jump|scp:target:/etc/hosts" "root")
    "/ssh:jump|ssh:target|sudo:root@target:/etc/hosts")))

(ert-deftest auto-sudoedit-path-from-tramp-ssh-like/sshfs-method ()
  "SSHFS method can't be a hop, so the hop should use SSH."
  (should
   (equal
    (auto-sudoedit-test-convert "/sshfs:example.com:/etc/hosts" "root")
    "/ssh:example.com|sudo:root@example.com:/etc/hosts")))

(defun auto-sudoedit-test-proxies ()
  "Return `tramp-default-proxies-alist' without the text properties tramp puts."
  (mapcar
   (lambda (entry) (list (nth 0 entry) (nth 1 entry) (substring-no-properties (nth 2 entry))))
   tramp-default-proxies-alist))

(ert-deftest auto-sudoedit-path-from-tramp-ssh-like/hop-registered-when-omitted ()
  "The hop should reach tramp even when tramp is set to omit ad-hoc proxies from names.
Since Emacs 29.2, `tramp-show-ad-hoc-proxies' is nil by default.
Tramp then drops the hop from the name and keeps it in `tramp-default-proxies-alist',
which is what the connection to the sudo name is made from."
  (let ((tramp-show-ad-hoc-proxies nil)
        (tramp-default-proxies-alist nil))
    (auto-sudoedit-path-from-tramp-ssh-like "/scp:admin%corp@[::1]#2222:/etc/hosts" "root")
    (should (equal (auto-sudoedit-test-proxies) '(("^::1#2222$" "^root$" "/ssh:admin%corp@[::1]#2222:"))))))

(ert-deftest auto-sudoedit-path-from-tramp-ssh-like/respects-ad-hoc-proxies-option ()
  "The conversion should leave the choice of showing the hops to the option of tramp.
Emacs rebuilds the name of a visited file with this option anyway,
so a name forced to keep the hops wouldn't survive in the buffer."
  ;; Before Emacs 29.2, tramp doesn't have this option and always shows the hops.
  (skip-unless (boundp 'tramp-show-ad-hoc-proxies))
  (let ((tramp-show-ad-hoc-proxies nil)
        (tramp-default-proxies-alist nil))
    (should
     (equal
      (auto-sudoedit-path-from-tramp-ssh-like "/ssh:example.com:/etc/hosts" "root")
      "/sudo:root@example.com:/etc/hosts"))))

(ert-deftest auto-sudoedit-current-path/file-buffer ()
  "In a file buffer, should return variable `buffer-file-name'."
  (with-temp-buffer
    (setq buffer-file-name "/tmp/test-file.el")
    (should (equal (auto-sudoedit-current-path) "/tmp/test-file.el"))))

(ert-deftest auto-sudoedit-current-path/dired-buffer ()
  "In a dired-like buffer, should return `list-buffers-directory'."
  (with-temp-buffer
    (setq buffer-file-name nil)
    (setq list-buffers-directory "/tmp/test-dir/")
    (should (equal (auto-sudoedit-current-path) "/tmp/test-dir/"))))

(ert-deftest auto-sudoedit-current-path/no-path ()
  "In a buffer with no file and no directory, should return nil."
  (with-temp-buffer
    (setq buffer-file-name nil)
    (setq list-buffers-directory nil)
    (should (null (auto-sudoedit-current-path)))))

(ert-deftest auto-sudoedit-current-user/local-path ()
  "For a local path, should return function `user-login-name'."
  (should (equal (auto-sudoedit-current-user "/etc/hosts") (user-login-name))))

(ert-deftest auto-sudoedit-current-user/tramp-path ()
  "For a tramp path, should return the remote user via function `tramp-get-remote-uid'."
  (cl-letf (((symbol-function 'tramp-get-remote-uid)
             (lambda (_ id-format)
               (when (eq id-format 'string)
                 "remoteuser"))))
    (should (equal (auto-sudoedit-current-user "/ssh:host:/etc/hosts") "remoteuser"))))

(ert-deftest auto-sudoedit-mode/enable-adds-hooks ()
  "Enabling the mode should add hooks."
  (unwind-protect
      (progn
        (auto-sudoedit-mode 1)
        (should (memq #'auto-sudoedit find-file-hook))
        (should (memq #'auto-sudoedit dired-mode-hook)))
    (auto-sudoedit-mode -1)))

(ert-deftest auto-sudoedit-mode/disable-removes-hooks ()
  "Disabling the mode should remove hooks."
  (auto-sudoedit-mode 1)
  (auto-sudoedit-mode -1)
  (should-not (memq #'auto-sudoedit find-file-hook))
  (should-not (memq #'auto-sudoedit dired-mode-hook)))

(ert-deftest auto-sudoedit-file-owner/existing-file ()
  "For an existing file, should return a string (the owner name)."
  ;; /etc/hosts should exist on any Unix-like system.
  (let ((owner (auto-sudoedit-file-owner "/etc/hosts")))
    (should (stringp owner))))

(ert-deftest auto-sudoedit-file-owner/nonexistent-file ()
  "For a nonexistent file, should return nil."
  (should (null (auto-sudoedit-file-owner "/nonexistent/path/file"))))

(ert-deftest auto-sudoedit-owner-writable-p/writable ()
  "File with owner write permission should return non-nil."
  (cl-letf (((symbol-function 'file-modes) (lambda (_) #o644)))
    (should (auto-sudoedit-owner-writable-p "/some/path"))))

(ert-deftest auto-sudoedit-owner-writable-p/not-writable ()
  "File without owner write permission should return nil."
  (cl-letf (((symbol-function 'file-modes) (lambda (_) #o444)))
    (should-not (auto-sudoedit-owner-writable-p "/some/path"))))

(ert-deftest auto-sudoedit-owner-writable-p/no-permission ()
  "File with no permissions at all should return nil."
  (cl-letf (((symbol-function 'file-modes) (lambda (_) #o000)))
    (should-not (auto-sudoedit-owner-writable-p "/some/path"))))

(ert-deftest auto-sudoedit-owner-writable-p/modes-unknown ()
  "When file modes cannot be determined, should assume writable."
  (cl-letf (((symbol-function 'file-modes) (lambda (_) nil)))
    (should (auto-sudoedit-owner-writable-p "/some/path"))))

(ert-deftest auto-sudoedit-owner-writable-p/group-writable-only ()
  "File writable by group but not owner should return nil."
  (cl-letf (((symbol-function 'file-modes) (lambda (_) #o464)))
    (should-not (auto-sudoedit-owner-writable-p "/some/path"))))

(ert-deftest auto-sudoedit-current-path/file-takes-priority ()
  "When both variable `buffer-file-name' and variable `list-buffers-directory' are set, file takes priority."
  (with-temp-buffer
    (setq buffer-file-name "/tmp/file.el")
    (setq list-buffers-directory "/tmp/dir/")
    (should (equal (auto-sudoedit-current-path) "/tmp/file.el"))))

(ert-deftest auto-sudoedit-sudoedit/calls-find-file-with-sudo-path ()
  "Function `auto-sudoedit-sudoedit' should call function `find-file' with the converted sudo path."
  (let (find-file-called-with)
    (cl-letf (((symbol-function 'auto-sudoedit-file-owner) (lambda (_) "root"))
              ((symbol-function 'auto-sudoedit-current-user) (lambda (_) "ncaq"))
              ((symbol-function 'find-file) (lambda (path) (setq find-file-called-with path))))
      (auto-sudoedit-sudoedit "/etc/hosts")
      (should (equal find-file-called-with "/sudo::/etc/hosts")))))

(ert-deftest auto-sudoedit-sudoedit/same-user-opens-original ()
  "Function `auto-sudoedit-sudoedit' with same user should open the original path."
  (let (find-file-called-with)
    (cl-letf (((symbol-function 'auto-sudoedit-file-owner) (lambda (_) "ncaq"))
              ((symbol-function 'auto-sudoedit-current-user) (lambda (_) "ncaq"))
              ((symbol-function 'find-file) (lambda (path) (setq find-file-called-with path))))
      (auto-sudoedit-sudoedit "/home/ncaq/file.txt")
      (should (equal find-file-called-with "/home/ncaq/file.txt")))))

(ert-deftest auto-sudoedit/file-buffer-not-writable ()
  "Hook should reopen file via sudo when owned by a different user."
  (with-temp-buffer
    (setq buffer-file-name "/etc/hosts")
    (let ((auto-sudoedit-ask nil)
          (recentf-list (list "/etc/hosts"))
          revert-buffer-args)
      (cl-letf (((symbol-function 'auto-sudoedit-file-owner) (lambda (_) "root"))
                ((symbol-function 'auto-sudoedit-current-user) (lambda (_) "ncaq"))
                ((symbol-function 'tramp-tramp-file-p) (lambda (_) nil))
                ((symbol-function 'set-visited-file-name) (lambda (path &optional _) (setq buffer-file-name path)))
                ((symbol-function 'revert-buffer) (lambda (&rest args) (setq revert-buffer-args args))))
        (auto-sudoedit)
        (should (equal buffer-file-name "/sudo::/etc/hosts"))
        ;; The old path should be removed from recentf-list.
        (should (null recentf-list))
        ;; revert-buffer should be called with (t t) to skip confirmation.
        (should (equal revert-buffer-args '(t t)))))))

(ert-deftest auto-sudoedit/same-user-no-change ()
  "Hook should not change anything when file is owned by current user."
  (with-temp-buffer
    (setq buffer-file-name "/home/ncaq/file.txt")
    (let ((auto-sudoedit-ask nil)
          (original-name buffer-file-name))
      (cl-letf (((symbol-function 'auto-sudoedit-file-owner) (lambda (_) "ncaq"))
                ((symbol-function 'auto-sudoedit-current-user) (lambda (_) "ncaq")))
        (auto-sudoedit)
        (should (equal buffer-file-name original-name))))))

(ert-deftest auto-sudoedit/nil-path-no-error ()
  "Hook should not error when current path is nil."
  (with-temp-buffer
    (setq buffer-file-name nil)
    (setq list-buffers-directory nil)
    (should-not (auto-sudoedit))))

(ert-deftest auto-sudoedit/ask-confirmed ()
  "Hook should proceed when variable `auto-sudoedit-ask' is t and user confirms."
  (with-temp-buffer
    (setq buffer-file-name "/etc/hosts")
    (let ((auto-sudoedit-ask t)
          (recentf-list (list "/etc/hosts"))
          revert-buffer-called)
      (cl-letf (((symbol-function 'auto-sudoedit-file-owner) (lambda (_) "root"))
                ((symbol-function 'auto-sudoedit-current-user) (lambda (_) "ncaq"))
                ((symbol-function 'tramp-tramp-file-p) (lambda (_) nil))
                ((symbol-function 'y-or-n-p) (lambda (_) t))
                ((symbol-function 'set-visited-file-name) (lambda (path &optional _) (setq buffer-file-name path)))
                ((symbol-function 'revert-buffer) (lambda (&rest _) (setq revert-buffer-called t))))
        (auto-sudoedit)
        (should (equal buffer-file-name "/sudo::/etc/hosts"))
        (should revert-buffer-called)))))

(ert-deftest auto-sudoedit/ask-denied ()
  "Hook should not proceed when variable `auto-sudoedit-ask' is t and user denies."
  (with-temp-buffer
    (setq buffer-file-name "/etc/hosts")
    (let ((auto-sudoedit-ask t)
          (original-name buffer-file-name))
      (cl-letf (((symbol-function 'auto-sudoedit-file-owner) (lambda (_) "root"))
                ((symbol-function 'auto-sudoedit-current-user) (lambda (_) "ncaq"))
                ((symbol-function 'tramp-tramp-file-p) (lambda (_) nil))
                ((symbol-function 'y-or-n-p) (lambda (_) nil)))
        (auto-sudoedit)
        (should (equal buffer-file-name original-name))))))

(ert-deftest auto-sudoedit/recentf-not-popped-when-different ()
  "Hook should not pop recentf-list when the top entry differs from current path."
  (with-temp-buffer
    (setq buffer-file-name "/etc/hosts")
    (let ((auto-sudoedit-ask nil)
          (recentf-list (list "/some/other/file"))
          revert-buffer-called)
      (cl-letf (((symbol-function 'auto-sudoedit-file-owner) (lambda (_) "root"))
                ((symbol-function 'auto-sudoedit-current-user) (lambda (_) "ncaq"))
                ((symbol-function 'tramp-tramp-file-p) (lambda (_) nil))
                ((symbol-function 'set-visited-file-name) (lambda (path &optional _) (setq buffer-file-name path)))
                ((symbol-function 'revert-buffer) (lambda (&rest _) (setq revert-buffer-called t))))
        (auto-sudoedit)
        (should (equal recentf-list (list "/some/other/file")))
        (should revert-buffer-called)))))

(ert-deftest auto-sudoedit/tramp-writable-no-change ()
  "Hook should not reopen when tramp file is already writable."
  (with-temp-buffer
    (setq buffer-file-name "/ssh:host:/etc/hosts")
    (let ((auto-sudoedit-ask nil)
          (original-name buffer-file-name))
      (cl-letf (((symbol-function 'auto-sudoedit-file-owner) (lambda (_) "root"))
                ((symbol-function 'auto-sudoedit-current-user) (lambda (_) "ncaq"))
                ((symbol-function 'tramp-tramp-file-p) (lambda (_) t))
                ((symbol-function 'tramp-sh-handle-file-writable-p) (lambda (_) t)))
        (auto-sudoedit)
        (should (equal buffer-file-name original-name))))))

(ert-deftest auto-sudoedit/tramp-not-writable-reopens ()
  "Hook should reopen via sudo when tramp file is not writable."
  (with-temp-buffer
    (setq buffer-file-name "/ssh:host:/etc/hosts")
    (let ((auto-sudoedit-ask nil)
          (recentf-list nil)
          revert-buffer-called)
      (cl-letf (((symbol-function 'auto-sudoedit-file-owner) (lambda (_) "root"))
                ((symbol-function 'auto-sudoedit-current-user) (lambda (_) "ncaq"))
                ((symbol-function 'tramp-tramp-file-p) (lambda (_) t))
                ((symbol-function 'tramp-sh-handle-file-writable-p) (lambda (_) nil))
                ((symbol-function 'set-visited-file-name) (lambda (path &optional _) (setq buffer-file-name path)))
                ((symbol-function 'revert-buffer) (lambda (&rest _) (setq revert-buffer-called t))))
        (auto-sudoedit-test-with-hops-shown
          (auto-sudoedit))
        (should (equal buffer-file-name "/ssh:host|sudo:root@host:/etc/hosts"))
        (should revert-buffer-called)))))

(ert-deftest auto-sudoedit/dired-buffer-not-writable ()
  "Hook should update variable `dired-directory' when directory is owned by another user."
  (with-temp-buffer
    (setq buffer-file-name nil)
    (setq dired-directory "/root/")
    (setq list-buffers-directory "/root/")
    (setq default-directory "/root/")
    (let ((auto-sudoedit-ask nil)
          (recentf-list nil)
          revert-buffer-args
          unadvertise-called-with
          advertise-called)
      (cl-letf (((symbol-function 'auto-sudoedit-file-owner) (lambda (_) "root"))
                ((symbol-function 'auto-sudoedit-current-user) (lambda (_) "ncaq"))
                ((symbol-function 'tramp-tramp-file-p) (lambda (_) nil))
                ((symbol-function 'dired-unadvertise) (lambda (dir) (setq unadvertise-called-with dir)))
                ((symbol-function 'dired-advertise) (lambda () (setq advertise-called t)))
                ((symbol-function 'revert-buffer) (lambda (&rest args) (setq revert-buffer-args args))))
        (auto-sudoedit)
        (should (equal dired-directory "/sudo::/root/"))
        (should (equal list-buffers-directory "/sudo::/root/"))
        (should (equal default-directory "/sudo::/root/"))
        (should (equal unadvertise-called-with "/root/"))
        (should advertise-called)
        (should (equal revert-buffer-args '(t t)))))))

(ert-deftest auto-sudoedit-mode/toggle ()
  "Enabling then disabling the mode should restore original hook state."
  (auto-sudoedit-mode -1)
  (let ((original-find-file-hook (copy-sequence find-file-hook))
        (original-dired-mode-hook (copy-sequence dired-mode-hook)))
    (unwind-protect
        (progn
          (auto-sudoedit-mode 1)
          (auto-sudoedit-mode -1)
          (should (equal find-file-hook original-find-file-hook))
          (should (equal dired-mode-hook original-dired-mode-hook)))
      (auto-sudoedit-mode -1))))

(ert-deftest auto-sudoedit-mode/lighter ()
  "Mode lighter should be \" ASE\"."
  (unwind-protect
      (progn
        (auto-sudoedit-mode 1)
        (should (member '(auto-sudoedit-mode " ASE") minor-mode-alist)))
    (auto-sudoedit-mode -1)))

;; Local Variables:
;; fill-column: 120
;; End:
;;; auto-sudoedit-test.el ends here
