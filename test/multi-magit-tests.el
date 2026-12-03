;;; multi-magit-tests.el --- Tests for multi-magit  -*- lexical-binding: t -*-

;;; Commentary:

;; Run with:
;;
;;   emacs -Q --batch -L . -l test/multi-magit-tests.el \
;;     -f ert-run-tests-batch-and-exit
;;
;; after making Magit and dash loadable, e.g. with `package-initialize'.

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'multi-magit)

(defun multi-magit-tests--process-advice-p ()
  (and (advice-member-p #'multi-magit--around-magit-process-setup
                        'magit-process-setup)
       (advice-member-p #'multi-magit--after-magit-process-finish
                        'magit-process-finish)
       t))

(defun multi-magit-tests--status-refresh-p ()
  "Return t if all of the status refresh group is installed.
Return nil if none of it is, and signal an error if only part is."
  (let ((parts
         (list (and (advice-member-p #'multi-magit--around-magit-mode-get-buffers
                                     'magit-mode-get-buffers)
                    t)
               (and (memq #'multi-magit--reset-status-refreshed
                          (default-value 'magit-pre-refresh-hook))
                    t)
               (and (memq #'multi-magit--maybe-refresh
                          (default-value 'magit-post-refresh-hook))
                    t))))
    (cond ((cl-every #'identity parts) t)
          ((cl-notany #'identity parts) nil)
          (t (error "Status refresh group partly installed: %S" parts)))))

(defun multi-magit-tests--git (&rest args)
  (unless (zerop (apply #'call-process "git" nil nil nil args))
    (error "git %S failed in %s" args default-directory)))

(defun multi-magit-tests--make-repo (parent name)
  (let ((default-directory (file-name-as-directory
                            (expand-file-name name parent))))
    (make-directory default-directory t)
    (multi-magit-tests--git "init" "-q" "-b" "main")
    (multi-magit-tests--git "config" "user.name" "Test")
    (multi-magit-tests--git "config" "user.email" "test@example.com")
    (write-region "x\n" nil "file")
    (multi-magit-tests--git "add" "file")
    (multi-magit-tests--git "commit" "-q" "-m" "Initial commit")
    default-directory))

(defmacro multi-magit-tests--with-repos (vars &rest body)
  "Bind VARS to new git repositories, selected for multi-magit, in BODY."
  (declare (indent 1))
  (let ((dir (make-symbol "dir")))
    `(let* ((,dir (make-temp-file "multi-magit-tests" t))
            ,@(mapcar (lambda (var)
                        `(,var (multi-magit-tests--make-repo
                                ,dir ,(symbol-name var))))
                      vars)
            (multi-magit-selected-repositories (list ,@vars))
            (magit-repository-directories (list (cons ,dir 1))))
       (unwind-protect
           (progn ,@body)
         (dolist (name (list multi-magit-status-buffer-name
                             "*multi-magit-process*"))
           (when (get-buffer name)
             (kill-buffer name)))
         ;; Leave the advice as a fresh load would, for the next test.
         (multi-magit--disable-status-refresh)
         (advice-remove 'magit-process-setup
                        #'multi-magit--around-magit-process-setup)
         (advice-remove 'magit-process-finish
                        #'multi-magit--after-magit-process-finish)
         (delete-directory ,dir t)))))

(defun multi-magit-tests--wait-for-processes ()
  "Wait until git finished and multi-magit collected its output.
Processes are dead before their sentinels, which call
`magit-process-finish', have run."
  (with-timeout (10 (error "Timed out waiting for git: %S pending"
                           (length multi-magit-pending-process-sections)))
    (while (or (cl-some #'process-live-p (process-list))
               multi-magit-pending-process-sections)
      (accept-process-output nil 0.05))))

(ert-deftest multi-magit-a-load-changes-nothing ()
  "Loading multi-magit adds no advice, hooks or section types.
Named to run first, before other tests use multi-magit."
  (should-not (multi-magit-tests--process-advice-p))
  (should-not (multi-magit-tests--status-refresh-p))
  (should-not (assq 'multi-magit-repo magit--section-type-alist))
  (should-not (rassq 'multi-magit-repo-section magit--section-type-alist)))

(ert-deftest multi-magit-status-refresh-lives-with-buffer ()
  "The status refresh group exists only while the status buffer does."
  (multi-magit-tests--with-repos (repo-a repo-b)
    (should-not (multi-magit-tests--status-refresh-p))
    (multi-magit-status)
    (should (get-buffer multi-magit-status-buffer-name))
    (should (multi-magit-tests--status-refresh-p))
    (should-not (multi-magit-tests--process-advice-p))
    ;; Calling it again doesn't add anything twice.
    (multi-magit-status)
    (should (= 1 (cl-count #'multi-magit--maybe-refresh
                           (default-value 'magit-post-refresh-hook))))
    (kill-buffer multi-magit-status-buffer-name)
    (should-not (multi-magit-tests--status-refresh-p))
    (multi-magit-status)
    (should (multi-magit-tests--status-refresh-p))))

(ert-deftest multi-magit-status-refreshed-after-git ()
  "Running git in a selected repository refreshes the status buffer."
  (multi-magit-tests--with-repos (repo-a repo-b)
    (multi-magit-status)
    (let ((buffer (get-buffer multi-magit-status-buffer-name)))
      (set-window-buffer (selected-window) buffer)
      (with-current-buffer buffer
        (should-not (string-match-p "newfile" (buffer-string))))
      (let ((default-directory repo-b))
        (write-region "y\n" nil "newfile")
        (with-temp-buffer
          (magit-run-git "add" "newfile")))
      (with-current-buffer buffer
        (should (string-match-p "newfile" (buffer-string)))))))

(ert-deftest multi-magit-git-command-output ()
  "A multi-magit command installs the process advice and collects output."
  (multi-magit-tests--with-repos (repo-a repo-b)
    (should-not (multi-magit-tests--process-advice-p))
    (multi-magit-git-command "git rev-parse --abbrev-ref HEAD")
    (should (multi-magit-tests--process-advice-p))
    (multi-magit-tests--wait-for-processes)
    (with-current-buffer "*multi-magit-process*"
      (let ((output (buffer-string)))
        (should (string-match-p (regexp-quote "[repo-a]") output))
        (should (string-match-p (regexp-quote "[repo-b]") output))))
    (should-not multi-magit-pending-process-sections)))

(ert-deftest multi-magit-repos-overview-sections ()
  "Repository sections have their class, value and keymap."
  (multi-magit-tests--with-repos (repo-a)
    (with-temp-buffer
      (magit-section-mode)
      (let ((inhibit-read-only t))
        (magit-insert-section (root)
          (let ((default-directory repo-a))
            (multi-magit-insert-repos-overview))))
      (goto-char (point-min))
      (forward-line 1)
      (let ((section (magit-current-section)))
        (should (eq (eieio-object-class section) 'multi-magit-repo-section))
        (should (equal (magit-section-value-if 'multi-magit-repo-section)
                       repo-a))
        (should (eq (lookup-key (get-text-property (point) 'keymap) "\C-j")
                    'multi-magit-repo-visit))))))

(ert-deftest multi-magit-status-heading-visits-repo ()
  "RET on a repository heading in the status buffer visits the repository."
  (multi-magit-tests--with-repos (repo-a repo-b)
    (multi-magit-status)
    (with-current-buffer multi-magit-status-buffer-name
      (dolist (repo (list repo-a repo-b))
        (goto-char (point-min))
        (let ((section nil))
          (while (and (not section) (not (eobp)))
            (let ((s (magit-current-section)))
              (when (and (equal (oref s value) repo)
                         (= (point) (oref s start)))
                (setq section s)))
            (unless section (forward-line 1)))
          (should section)
          (should (eq (key-binding (kbd "RET")) 'multi-magit-repo-visit))
          (let ((status nil))
            (cl-letf (((symbol-function 'magit-status-setup-buffer)
                       (lambda (dir) (setq status dir))))
              (call-interactively (key-binding (kbd "RET"))))
            (should (equal status repo))))))))

(ert-deftest multi-magit-zz-unload ()
  "`unload-feature' leaves no advice or hooks behind.
Named to run last, since it unloads multi-magit."
  (let* ((dir (make-temp-file "multi-magit-tests" t))
         (repo (multi-magit-tests--make-repo dir "repo")))
    (unwind-protect
        (progn
          (setq multi-magit-selected-repositories (list repo))
          (multi-magit-status)
          (multi-magit-git-command "git status")
          (multi-magit-tests--wait-for-processes)
          (should (multi-magit-tests--process-advice-p))
          (should (multi-magit-tests--status-refresh-p))
          (unload-feature 'multi-magit t)
          (should-not (featurep 'multi-magit))
          (dolist (fn '(magit-process-setup magit-process-finish
                        magit-mode-get-buffers))
            (should-not (advice--p (advice--symbol-function fn))))
          (should-not (memq 'multi-magit--reset-status-refreshed
                            (default-value 'magit-pre-refresh-hook)))
          (should-not (memq 'multi-magit--maybe-refresh
                            (default-value 'magit-post-refresh-hook)))
          ;; Magit still works.
          (let ((default-directory repo))
            (magit-mode-get-buffers)))
      (dolist (name '("*Multi-Magit Status*" "*multi-magit-process*"))
        (when (get-buffer name)
          (kill-buffer name)))
      (delete-directory dir t))))

(provide 'multi-magit-tests)
;;; multi-magit-tests.el ends here
