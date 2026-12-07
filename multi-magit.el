;;; multi-magit.el --- Multi-repo support for Magit  -*- lexical-binding: t -*-

;; Copyright (C) 2017-2026 Luís Oliveira and contributors

;; Author: Luis Oliveira <loliveira@common-lisp.net>
;; Assisted-by: Claude:claude-opus-5-5
;; URL: https://github.com/luismbo/multi-magit
;; Package-Requires: ((emacs "25.1") (magit "3.3.0") (dash "2.11.0"))
;; Keywords: git tools vc magit
;; Version: 1.0.2

;; This file is not part of GNU Emacs.

;; This program is free software; you can redistribute it and/or modify
;; it under the terms of the GNU General Public License as published by
;; the Free Software Foundation, either version 3 of the License, or
;; (at your option) any later version.

;; This program is distributed in the hope that it will be useful,
;; but WITHOUT ANY WARRANTY; without even the implied warranty of
;; MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
;; GNU General Public License for more details.

;; You should have received a copy of the GNU General Public License
;; along with this program.  If not, see <https://www.gnu.org/licenses/>.

;;; Commentary:

;; multi-magit, Multi-Repository Magit, is a set of Magit extensions for
;; handling several repositories simultaneously.
;;
;; Select the repositories to work on with
;; `multi-magit-list-repositories', then use `multi-magit-status' to
;; see the status of all of them in a single buffer.  Other commands,
;; such as `multi-magit-list-branches' and `multi-magit-checkout',
;; operate on all selected repositories at once.  See the README for
;; details.

;;; Code:

(require 'magit)
(require 'magit-repos)
(require 'magit-status)
(require 'tabulated-list)
(require 'dash)
(require 'cl-lib)

(defgroup multi-magit nil
  "Controlling multiple repositories using Magit."
  :link '(url-link "https://github.com/luismbo/multi-magit")
  :group 'magit-extensions)

(defgroup multi-magit-faces nil
  "Faces used by Multi-Magit."
  :group 'multi-magit)

(defvar multi-magit-status-mode-map
  (let ((map (make-sparse-keymap)))
    (define-key map "g" 'multi-magit-status)
    (define-key map "q" 'magit-mode-bury-buffer)
    map)
  "Keymap for `multi-magit-status-mode'.")

(define-derived-mode multi-magit-status-mode magit-status-mode "Multi-Magit"
  "Major mode for showing the `magit-status' of multiple repositories."
  :group 'multi-magit
  (multi-magit--enable-status-refresh)
  (add-hook 'kill-buffer-hook #'multi-magit--disable-status-refresh nil t)
  (add-hook 'change-major-mode-hook
            #'multi-magit--disable-status-refresh nil t))

(easy-menu-define multi-magit-status-mode-menu multi-magit-status-mode-map
  "Multi-Magit menu."
  '("Multi-Magit"
    ["Checkout"          multi-magit-checkout t]
    ["Delete branches"   multi-magit-branch-delete t]
    ["List branches"     multi-magit-list-branches t]
    "---"
    ["List repositories" multi-magit-list-repositories t]
    "---"
    ["Git command"       multi-magit-git-command t]
    ["Shell command"     multi-magit-shell-command t]
    "---"
    ["Quit"    kill-this-buffer t] ; see note in `multi-magit-status-mode-map'
    ["Refresh" multi-magit-status t]))

(defun multi-magit--find-current-section ()
  "Return the section at point, or the nearest one above it.
Lines without a section of their own, or with only the
`multi-magit-toplevel' section, are skipped."
  (save-excursion
    (while (and (or (null (magit-current-section))
                    (eq 'multi-magit-toplevel
                        (oref (magit-current-section) type)))
                (not (eql -1 (forward-line -1)))))
    (magit-current-section)))

(defun multi-magit--current-repo (&optional section)
  "Return the repository that SECTION belongs to.
SECTION defaults to the section at or above point.  The repository
is the value of SECTION's ancestor just below the top-level section.
Return nil if SECTION is the top-level section."
  (setq section (or section (multi-magit--find-current-section)))
  (when section
    (let ((parent (oref section parent)))
      (when parent
        (if (null (oref parent parent))
            (oref section value)
            (multi-magit--current-repo parent))))))

;;;###autoload
(defun multi-magit-insert-uncommitted-changes ()
  "Insert a diffstat of changes in worktree relative to HEAD."
  (magit-insert-section (diffstat)
    (magit-insert-heading "Uncommitted changes")
    (magit-git-wash #'magit-diff-wash-diffs
                    "diff" "HEAD" "--stat" "--numstat" "--no-prefix")
    (insert "\n")))

;;;###autoload
(defun multi-magit-insert-committed-changes ()
  "Insert a diffstat and log of the commits not yet pushed upstream.
These are the commits since the merge-base of HEAD and @{upstream}."
  (let ((merge-base (magit-git-string "merge-base" "HEAD" "@{upstream}")))
    (when (and merge-base
               ;; When HEAD is the merge-base, the diff is empty.
               ;; magit-git2 answers `rev-parse' without git, so
               ;; checking first spares the diff; with git, the check
               ;; would cost a process of its own.
               (not (and (eq (bound-and-true-p magit-git2-mode) 'on)
                         (equal merge-base (magit-rev-verify "HEAD")))))
      (magit-insert-section (diffstat)
        (magit-insert-heading "Committed changes")
        (magit-git-wash #'magit-diff-wash-diffs
                        "diff" merge-base "HEAD" "--stat" "--numstat" "--no-prefix")
        (insert "\n")
        (if (fboundp 'magit--insert-log)
            (magit--insert-log nil "@{upstream}..")
          ;; For Magit before 4.0.0, which made `magit-insert-log'
          ;; obsolete.  `with-suppressed-warnings' would need Emacs 27.1.
          (with-no-warnings
            (magit-insert-log "@{upstream}..")))))))

;; Magit 4.3.0 added this option; see below.
(defvar magit-status-show-untracked-files)

(defun multi-magit--untracked-files-argument ()
  "The --untracked-files argument `magit-insert-untracked-files' would use.
Its choice: the local value of `magit-status-show-untracked-files',
then the local value of the git variable status.showUntrackedFiles,
then the global value of `magit-status-show-untracked-files', which
lists no untracked files when nil.
Magit older than 4.3.0 has no such option and lists the untracked
files itself, so the status leaves them out."
  (format "--untracked-files=%s"
          (if (not (custom-variable-p 'magit-status-show-untracked-files))
              "no"
            (pcase (or (and (local-variable-p
                             'magit-status-show-untracked-files)
                            magit-status-show-untracked-files)
                       (pcase (magit-get "--local" "status.showUntrackedFiles")
                         ((or "no" "off" "false" "0") 'no)
                         ((or "yes" "on" "true" "1") t)
                         ("all" 'all))
                       magit-status-show-untracked-files)
              ((or 'nil 'no) "no")
              ('all "all")
              (_ "normal")))))

(defun multi-magit--status-entries ()
  "The entries of `git status --porcelain' in the current repository.
A list of (X Y PATH), X and Y being the status characters of PATH in
the index and in the worktree.  Read once per buffer, repository and
refresh, which the sections of the buffer share."
  (magit--with-refresh-cache
      (list 'multi-magit--status-entries (current-buffer) default-directory)
    (let ((items (magit-git-items "status" "-z" "--porcelain"
                                  (multi-magit--untracked-files-argument)
                                  "--"))
          entries)
      (while items
        (let ((item (pop items)))
          (when (> (length item) 3)
            (let ((x (aref item 0))
                  (y (aref item 1)))
              (push (list x y (substring item 3)) entries)
              ;; The original path of a rename or copy follows as an
              ;; item of its own.
              (when (or (memq x '(?R ?C)) (memq y '(?R ?C)))
                (pop items))))))
      (nreverse entries))))

(defun multi-magit--status-has (predicate)
  "Whether PREDICATE holds for some entry of the status.
PREDICATE is called with the X, Y and PATH of an entry."
  (--some (apply predicate it) (multi-magit--status-entries)))

(defun multi-magit--staged-p (x y _path)
  "Whether `git diff --cached' shows the entry X Y.
A change in the index, but also a file added with intent to add (Y is
A, or R when renamed in the worktree): Magit passes that diff
--ita-visible-in-index, so it shows the file as new."
  (or (not (memq x '(?\s ?? ?!)))
      (memq y '(?A ?R))))

(defun multi-magit--unstaged-p (_x y _path)
  "Whether `git diff' shows the entry X Y: a change in the worktree."
  (not (memq y '(?\s ?? ?!))))

;;;###autoload
(defun multi-magit-insert-untracked-files ()
  "Like `magit-insert-untracked-files', from the shared `git status'.
The status also tells `multi-magit-insert-unstaged-changes' and
`multi-magit-insert-staged-changes' whether to run `git diff'.
With a file filter in the buffer, or with Magit older than 4.3.0,
whose untracked files the status does not list, Magit's own section
lists them."
  (if (or magit-buffer-diff-files
          (not (custom-variable-p 'magit-status-show-untracked-files)))
      (magit-insert-untracked-files)
    (magit-insert-files 'untracked
                        (lambda (_files)
                          (--keep (and (eq (car it) ??) (nth 2 it))
                                  (multi-magit--status-entries))))))

;;;###autoload
(defun multi-magit-insert-unstaged-changes ()
  "Like `magit-insert-unstaged-changes', skipping a needless `git diff'.
No `git diff' runs when `git status' shows nothing unstaged: the
section would be empty."
  (when (or magit-buffer-diff-files
            (multi-magit--status-has #'multi-magit--unstaged-p))
    (magit-insert-unstaged-changes)))

;;;###autoload
(defun multi-magit-insert-staged-changes ()
  "Like `magit-insert-staged-changes', skipping a needless `git diff'.
No `git diff' runs when `git status' shows nothing staged: the section
would be empty."
  (when (or magit-buffer-diff-files
            (multi-magit--status-has #'multi-magit--staged-p))
    (magit-insert-staged-changes)))

(defvar multi-magit-selected-repositories nil
  "The list of selected repositories.
These are the repositories that `multi-magit-status' displays and
that the other multi-magit commands operate on.")

(defun multi-magit--repo-name (repo)
  "Return the name of REPO, the last component of its directory."
  (file-name-nondirectory (directory-file-name repo)))

(defun multi-magit--all-repositories ()
  "Return an alist mapping unique names to all known repositories.
These are the repositories in `multi-magit-selected-repositories'
and those that `magit-list-repos' finds."
  (magit-list-repos-uniquify
   (--map (cons (multi-magit--repo-name it) it)
          (cl-remove-duplicates (append multi-magit-selected-repositories
                                        (magit-list-repos))
                                :test #'string=))))

(defun multi-magit--selected-repositories ()
  "Return an alist mapping unique names to the selected repositories."
  (magit-list-repos-uniquify
   (--map (cons (multi-magit--repo-name it)
                it)
          multi-magit-selected-repositories)))

;;;###autoload
(defun multi-magit-select-repository (&optional directory)
  "Select DIRECTORY's repository."
  (interactive)
  (let ((repo (magit-toplevel directory)))
    (if (null repo)
        (user-error "Multi-magit: couldn't find a repository here")
      (setq multi-magit-selected-repositories
            (cl-delete-duplicates
             (cl-merge 'list
                       (list repo)
                       (cl-copy-list multi-magit-selected-repositories)
                       #'string<)
             :test #'string=))
      (message "multi-magit: %s selected." repo))))

;;;###autoload
(defun multi-magit-unselect-repository (&optional directory)
  "Unselect DIRECTORY's repository."
  (interactive)
  (let ((repo (magit-toplevel directory)))
    (if (null repo)
        (user-error "Multi-magit: couldn't find a repository here")
      (setq multi-magit-selected-repositories
            (remove repo multi-magit-selected-repositories))
      (message "multi-magit: %s unselected." repo))))

;;;; Multi-repository Commands

(defvar multi-magit-record-process-setup nil)
(defvar multi-magit-pending-process-sections nil)

(defun multi-magit-process-buffer ()
  "Return the buffer for the output of multi-magit commands.
Create it if it doesn't exist."
  (get-buffer-create "*multi-magit-process*"))

(defun multi-magit--after-magit-process-finish (arg &optional process-buf
                                                    _command-buf _default-dir
                                                    section)
  "Copy the output of a finished git process to its multi-magit section.
This is :after advice for `magit-process-finish', which receives
either the process as ARG, or its exit status as ARG along with
PROCESS-BUF and its process SECTION.  When
`multi-magit--around-magit-process-setup' recorded SECTION, replace
the placeholder it inserted in `multi-magit-process-buffer' with the
repository's name, colored by the exit status, and the output."
  (unless (integerp arg)
    (setq process-buf (process-buffer arg))
    (setq section     (process-get arg 'section))
    (setq arg         (process-exit-status arg)))
  (when (and section (bufferp process-buf))
    (with-current-buffer (multi-magit-process-buffer)
      (let ((inhibit-read-only t)
            (target-section (cdr (assq section multi-magit-pending-process-sections))))
        (when target-section
          (let ((repo-name (with-current-buffer process-buf
                             (multi-magit--repo-name default-directory))))
            (setq multi-magit-pending-process-sections
                  (assq-delete-all section
                                   multi-magit-pending-process-sections))
            (save-excursion
              (goto-char (oref target-section start))
              ;; 1+ at the end because we've inserted an extra
              ;; newline in `multi-magit--around-magit-process-setup'.
              (delete-region (oref target-section start)
                             (1+ (oref target-section end)))
              (insert (propertize (concat "[" repo-name "]")
                                  'font-lock-face (if (= arg 0)
                                                      'magit-process-ok
                                                    'magit-process-ng)))
              (insert-buffer-substring process-buf
                                       (oref section start)
                                       (oref section end)))))))))

(defun multi-magit--around-magit-process-setup (original-function program args)
  "Record the process section set up by ORIGINAL-FUNCTION.
This is :around advice for `magit-process-setup', called with PROGRAM
and ARGS.  While `multi-magit-record-process-setup' is non-nil,
insert a placeholder section for the process in
`multi-magit-process-buffer' and push both sections onto
`multi-magit-pending-process-sections', for
`multi-magit--after-magit-process-finish' to fill in."
  (let ((result (funcall original-function program args)))
    (when multi-magit-record-process-setup
      (let ((section (cdr result)))
        (cl-assert (magit-section-match 'process section))
        (push (cons section
                    (with-current-buffer (multi-magit-process-buffer)
                      (let ((inhibit-read-only t))
                        (goto-char (point-max))
                        ;; `magit-process-insert-section' jumps to (1-
                        ;; (point-max)) for some reason and this gives
                        ;; us trouble. This is probably not the right
                        ;; fix.
                        (insert "\n"))
                      (prog1 (magit-process-insert-section
                              default-directory program args
                              nil nil)
                        (backward-char 1))))
              multi-magit-pending-process-sections)))
    result))

(defun multi-magit--enable-process-advice ()
  "Advise Magit's process functions for `multi-magit--call-with-process'.
The advice copies the output of each git process that a multi-magit
command starts to `multi-magit-process-buffer'.  It stays in place
afterwards, since those processes finish asynchronously, and does
nothing for processes that multi-magit commands didn't start."
  (advice-add 'magit-process-setup
              :around #'multi-magit--around-magit-process-setup)
  (advice-add 'magit-process-finish
              :after #'multi-magit--after-magit-process-finish))

(defun multi-magit--call-with-process (fn)
  "Call FN, then show the output of its git processes.
Clear `multi-magit-process-buffer', call FN while recording the
processes it starts, and display that buffer.  The output of each
process is copied there when it finishes."
  (multi-magit--enable-process-advice)
  (let ((buffer (multi-magit-process-buffer)))
    (with-current-buffer buffer
      (let ((inhibit-read-only t))
        (setq default-directory temporary-file-directory) ; HACK
        (erase-buffer)
        (magit-process-mode)
        ;; HACK: disable hooks that don't appreciate multi-magit's setup due to
        ;; markers being in the wrong buffer.
        (setq-local magit-section-highlight-hook nil)
        (setq-local magit-section-unhighlight-hook nil)))
    (let ((multi-magit-record-process-setup t)
          (magit-process-popup-time -1))
      (funcall fn))
    (magit-display-buffer buffer)))

(defmacro multi-magit--with-process (&rest body)
  "Evaluate BODY, collecting its git output in `multi-magit-process-buffer'.
See `multi-magit--call-with-process'."
  (declare (indent defun) (debug (body)))
  `(multi-magit--call-with-process (lambda () ,@body)))

(defun multi-magit-list-common-branches ()
  "Return the local branches that every selected repository has."
  (-reduce '-intersection
           (--map (let ((default-directory it))
                    (magit-list-refs "refs/heads/" "%(refname:short)"))
                  multi-magit-selected-repositories)))

(defun multi-magit--read-branch (prompt)
  "Read, with PROMPT, a branch that every selected repository has."
  (magit-completing-read prompt
                         (multi-magit-list-common-branches)
                         nil nil nil
                         'magit-revision-history))

;;;###autoload
(defun multi-magit-checkout (branch)
  "Checkout BRANCH for each selected repository."
  (interactive (list (multi-magit--read-branch "Checkout")))
  (multi-magit--with-process
    (dolist (repo multi-magit-selected-repositories)
      (let ((default-directory repo)
            (inhibit-message t))
        (call-interactively #'magit-checkout branch)))))

;;;###autoload
(defun multi-magit-branch-delete (branch)
  "Delete BRANCH for each selected repository."
  (interactive (list (multi-magit--read-branch "Delete")))
  (multi-magit--with-process
    (dolist (repo multi-magit-selected-repositories)
      (let ((default-directory repo)
            (inhibit-message t))
        (call-interactively #'magit-branch-delete (list branch) t)))))

(defun multi-magit--shell-command (command)
  "Run shell COMMAND asynchronously in each selected repository.
The output is collected in `multi-magit-process-buffer'."
  (multi-magit--with-process
    (dolist (repo multi-magit-selected-repositories)
      (let ((default-directory repo)
            (inhibit-message t)
            (process-environment process-environment))
        (with-current-buffer (magit-process-buffer t)
          (push "GIT_PAGER=cat" process-environment)
          (magit-start-process shell-file-name nil
                               shell-command-switch command))))))

;;;###autoload
(defun multi-magit-git-command (command)
  "Execute COMMAND asynchronously for each selected repository.

Interactively, prompt for COMMAND in the minibuffer.  \"git \" is
used as initial input, but can be deleted to run another command.

COMMAND is run in the top-level directory of each repository."
  (interactive (list (read-shell-command "Shell command: "
                                         "git "
                                         'magit-git-command-history)))
  (multi-magit--shell-command command))

;;;###autoload
(defun multi-magit-shell-command (command)
  "Execute COMMAND asynchronously for each selected repository.

Interactively, prompt for COMMAND in the minibuffer.  COMMAND is
run in the top-level directory of each repository."
  (interactive (list (read-shell-command "Shell command: "
                                         nil
                                         'magit-git-command-history)))
  (multi-magit--shell-command command))

;;;; Select/unselect Repositories

(defface multi-magit-repolist-repo-face
  '((((class color) (background light)) :inherit magit-branch-local)
    (((class color) (background  dark)) :inherit magit-branch-local))
  "Face for repository names in `multi-magit-list-repositories'."
  :group 'multi-magit-faces)

(defun multi-magit-repolist-column-status (_spec)
  "Insert letters if there are uncommitted changes.

Show N if there is at least one untracked file.
Show U if there is at least one unstaged file.
Show S if there is at least one staged file."
  (concat (if (magit-untracked-files) "N" "")
          (if (magit-unstaged-files)  "U" "")
          (if (magit-staged-files)    "S" "")))

(defun multi-magit-repolist-column-repo (spec)
  "Insert the identification of the repository.
SPEC is the column specification, whose :id is the repository's name."
  (propertize (cadr (assq :id spec)) 'font-lock-face 'multi-magit-repolist-repo-face))

(defcustom multi-magit-repolist-columns
  '(("Name"    25 magit-repolist-column-ident nil)
    ("Version" 25 magit-repolist-column-version nil)
    ("B<U"      3 magit-repolist-column-unpulled-from-upstream
     ((:right-align t)
      (:help-echo "Upstream changes not in branch")))
    ("B>U"      3 magit-repolist-column-unpushed-to-upstream
     ((:right-align t)
      (:help-echo "Local changes not in upstream")))
    ("Path"    99 magit-repolist-column-path nil))
  "List of columns displayed by `multi-magit-list-repositories'.

Each element has the form (HEADER WIDTH FORMAT PROPS).

HEADER is the string displayed in the header.  WIDTH is the width
of the column.  FORMAT is a function that is called with one
argument, the repository identification (usually its basename),
and with `default-directory' bound to the toplevel of its working
tree.  It has to return a string to be inserted or nil.  PROPS is
an alist that supports the keys `:right-align' and `:pad-right'.
Some entries also use `:help-echo', but `tabulated-list' does not
actually support that yet."
  :group 'multi-magit
  :type `(repeat (list :tag "Column"
                       (string   :tag "Header Label")
                       (integer  :tag "Column Width")
                       (function :tag "Inserter Function")
                       (repeat   :tag "Properties"
                                 (list (choice :tag "Property"
                                               (const :right-align)
                                               (const :pad-right)
                                               (symbol))
                                       (sexp   :tag "Value"))))))

(defun multi-magit-repolist-toggle-repository ()
  "Select or unselect DIRECTORY's repository."
  (interactive)
  (let* ((item (tabulated-list-get-id))
         (repo (when item (magit-toplevel item))))
    (cond ((null repo)
           (user-error "There is no repository at point"))
          ((member repo multi-magit-selected-repositories)
           (multi-magit-unselect-repository repo)
           (tabulated-list-put-tag " "))
          (t
           (multi-magit-select-repository repo)
           (tabulated-list-put-tag "*")))))

(defvar multi-magit-repolist-mode-map
  (let ((map (make-sparse-keymap)))
    (set-keymap-parent map tabulated-list-mode-map)
    (define-key map "g" 'multi-magit-list-repositories)
    (define-key map (if (featurep 'jkl) [return] (kbd "C-m"))
      'multi-magit-repolist-toggle-repository)
    map)
  "Local keymap for Multi-Magit-Repolist mode buffers.")

(define-derived-mode multi-magit-repolist-mode magit-repolist-mode "Repos"
  "Major mode for managing the list of selected Git repositories."
  (setq tabulated-list-padding 2)
  (tabulated-list-init-header))

;;;###autoload
(defun multi-magit-list-repositories ()
  "Display a list of repositories for selection.

Use the options `magit-repository-directories' and
`magit-repository-directories-depth' to control which
repositories are displayed."
  (interactive)
  (if magit-repository-directories
      (with-current-buffer (get-buffer-create "*Multi-Magit Repositories*")
        (let ((magit-repolist-columns multi-magit-repolist-columns))
          (multi-magit-repolist-mode))
        (setq tabulated-list-format
              (vconcat (mapcar (pcase-lambda (`(,title ,width ,_fn ,props))
                                 (nconc (list title width t)
                                        (-flatten props)))
                               multi-magit-repolist-columns)))
        (setq tabulated-list-entries
              (mapcar (pcase-lambda (`(,id . ,path))
                        (let ((default-directory path))
                          (list path
                                (vconcat
                                 (mapcar (pcase-lambda (`(,title ,width ,fn ,props))
                                           (or (funcall fn `((:id ,id)
                                                             (:title ,title)
                                                             (:width ,width)
                                                             ,@props))
                                               ""))
                                         multi-magit-repolist-columns)))))
                      (multi-magit--all-repositories)))
        (tabulated-list-init-header)
        (tabulated-list-print)
        (save-excursion
          (goto-char (point-min))
          (while (tabulated-list-get-id)
            (when (member (file-name-as-directory (tabulated-list-get-id))
                          multi-magit-selected-repositories)
              (tabulated-list-put-tag "*"))
            (forward-line)))
        (switch-to-buffer (current-buffer)))
    (message "You need to customize `magit-repository-directories' %s"
             "before you can list repositories")))

;;;; List Branches

(defvar multi-magit-branchlist-mode-map
  (let ((map (make-sparse-keymap)))
    (set-keymap-parent map tabulated-list-mode-map)
    (define-key map "g" 'multi-magit-list-branches)
    (define-key map "q" 'magit-mode-bury-buffer)
    (define-key map (kbd "C-k") 'multi-magit-branchlist-delete)
    (define-key map (if (featurep 'jkl) [return] (kbd "C-m"))
      'multi-magit-branchlist-checkout)
    map)
  "Local keymap for Multi-Magit-Branchlist mode buffers.")

(easy-menu-define multi-magit-branchlist-mode-menu multi-magit-branchlist-mode-map
  "Menu for `multi-magit-branchlist-mode'."
  '("Multi-Magit Branches"
    ["Checkout" multi-magit-branchlist-checkout t]
    ["Delete"   multi-magit-branchlist-delete t]
    "---"
    ["Quit"     kill-buffer t]
    ["Refresh"  multi-magit-list-branches t]))

(defun multi-magit--human-readable-time-since (seconds)
  "Return how long ago SECONDS was, in a short form such as \"3d\".
SECONDS is a time in seconds since the epoch.  Months and years are
approximated as 30 and 365 days."
  (let* ((seconds (truncate (float-time (time-since (seconds-to-time seconds)))))
         (minutes (truncate seconds 60)))
    (if (zerop minutes)
        (format "%ss" seconds)
      (let ((hours (truncate minutes 60)))
        (if (zerop hours)
            (format "%sm" minutes)
          (let ((days (truncate hours 24)))
            (if (zerop days)
                (format "%sh" hours)
              (let ((weeks (truncate days 7)))
                (if (zerop weeks)
                    (format "%sd" days)
                  ;; just an approximation
                  (let ((months (truncate days 30)))
                    (if (zerop months)
                        (format "%sw" weeks)
                      ;; ditto
                      (let ((years (truncate days 365)))
                        (if (zerop years)
                            (format "%smo" months)
                          (format "%sy" years))))))))))))))

(defun multi-magit--tabulated-list-printer (id cols)
  "Print the branch list entry with ID and COLS.
Like `tabulated-list-print-entry', but show the second column, a
modification time, as the time since then.  This is the
`tabulated-list-printer' of `multi-magit-branchlist-mode'."
  (let ((new-cols (vector (elt cols 0)
                          (multi-magit--human-readable-time-since (elt cols 1))
                          (elt cols 2))))
    (tabulated-list-print-entry id new-cols)))

(defvar x-stretch-cursor)

(define-derived-mode multi-magit-branchlist-mode tabulated-list-mode "Branches"
  "Major mode for managing the list of selected Git repositories."
  (setq-local x-stretch-cursor  nil)
  (setq tabulated-list-padding  0)
  (setq tabulated-list-sort-key (cons "Branch" nil))
  (setq tabulated-list-format
        [("Branch" 30 t)
         ("Chg" 5 (lambda (e1 e2)
                    (> (elt (cl-second e1) 1)
                       (elt (cl-second e2) 1))))
         ("Repositories" 99 t)])
  (setq tabulated-list-printer #'multi-magit--tabulated-list-printer)
  (setq tabulated-list-padding 2)
  (tabulated-list-init-header))

(defun multi-magit-branchlist-checkout ()
  "Checkout the branch at point in its respective repositories.
Also set `multi-magit-selected-repositories' to these repositories."
  (interactive)
  (cl-destructuring-bind (&optional branch &rest repos)
      (tabulated-list-get-id)
    (when (null branch)
      (user-error "There is no branch at point"))
    (when (yes-or-no-p (format "Select %s and checkout `%s'? "
                               (mapconcat #'multi-magit--repo-name repos ", ")
                               branch))
      (setq multi-magit-selected-repositories
            (--map (file-name-as-directory it) repos))
      (multi-magit-checkout branch))))

(defun multi-magit-branchlist-delete ()
  "Delete branch at point in its respective repositories."
  (interactive)
  (cl-destructuring-bind (&optional branch &rest repos)
      (tabulated-list-get-id)
    (when (null branch)
      (user-error "There is no branch at point"))
    (let ((repo-names (mapconcat #'multi-magit--repo-name repos ", ")))
      (--when-let (--filter (let ((default-directory it))
                              (string= (magit-get-current-branch) branch))
                            repos)
        (user-error "Refusing to delete: `%s' is currently checked out in %s"
                    branch repo-names))
      (when (yes-or-no-p (format "Delete `%s' in %s? " branch repo-names))
        (tabulated-list-delete-entry)
        (let ((multi-magit-selected-repositories repos))
          (multi-magit-branch-delete branch))))))

(defun multi-magit--repo-branches+mtime (repo-path)
  "Return the local branches of the repository at REPO-PATH.
Each element is a list of a branch's name and the modification time,
in seconds since the epoch, of the file that holds its ref.  Return
nil if REPO-PATH has no .git directory, as in a secondary worktree."
  ;; (magit-list-refs "refs/heads/" "%(refname:short)") would be the proper way
  ;; to do this, but it's comparatively very slow (at least on Windows),
  ;; particularly if we want to grab the modification time from the commit
  ;; metadata too. Also, note that we want to exclude secondary worktrees.
  (when (file-directory-p (expand-file-name ".git" repo-path))
    (cl-remove-duplicates ; earlier occurences are removed, i.e.,
                          ; .git/refs/heads takes precedence over
                          ; .git/packed-refs.
     (append (let ((packed-refs (expand-file-name ".git/packed-refs" repo-path)))
               ;; We're certainly asking for trouble parsing packed-refs. :-(
               (when (file-exists-p packed-refs)
                 (let* ((mtime (float-time (cl-sixth (file-attributes packed-refs))))
                        (lines (with-temp-buffer
                                 (insert-file-contents packed-refs)
                                 (split-string (buffer-string) "\n" t)))
                        (heads (--filter (when it (string-match-p "^refs/heads/" it))
                                         (--map (cl-second (split-string it " " t))
                                                lines))))
                   (--map (list (file-name-nondirectory it) mtime) heads))))
             (--map (list (file-name-nondirectory it)
                          (float-time (cl-sixth (file-attributes it))))
                    (with-demoted-errors "multi-magit: error listing repository branches: %S"
                      (directory-files (expand-file-name ".git/refs/heads/" repo-path)
                                       t "[^.]"))))
     :test #'string=
     :key #'cl-first)))

;;;###autoload
(defun multi-magit-list-branches ()
  "Display a list of branches in all repositories, selected or unselected.

Use the options `magit-repository-directories' and
`magit-repository-directories-depth' to control which
repositories are displayed."
  (interactive)
  (if magit-repository-directories
      (with-current-buffer (get-buffer-create "*Multi-Magit Branches*")
        (multi-magit-branchlist-mode)
        (let ((branch->info (make-hash-table :test 'equal)))
          (cl-loop for (repo . path) in (multi-magit--all-repositories)
                   for default-directory = path
                   do (-each (multi-magit--repo-branches+mtime path)
                        (-lambda ((branch mtime))
                          (let ((info (or (gethash branch branch->info)
                                          (setf (gethash branch branch->info)
                                                (list nil nil nil)))))
                            (push repo (cl-first info))
                            (push path (cl-second info))
                            (setf (cl-third info)
                                  (max (or (cl-third info) 0) mtime))))))
          (setq tabulated-list-entries
                (cl-loop for branch being the hash-keys in branch->info
                         using (hash-value info)
                         collect (cl-destructuring-bind (repos paths last-changed) info
                                   (list (cons branch paths)
                                         (vector (propertize branch 'font-lock-face 'magit-branch-local)
                                                 last-changed
                                                 (mapconcat #'identity repos ", ")))))))
        (tabulated-list-print)
        (switch-to-buffer (current-buffer)))
    (message "You need to customize `magit-repository-directories' %s"
             "before you can list branches.")))

;;;; Multi-Magit Status

(defcustom multi-magit-status-sections-hook
  '(multi-magit-insert-untracked-files
    multi-magit-insert-unstaged-changes
    multi-magit-insert-staged-changes
    ;; multi-magit-insert-uncommitted-changes
    multi-magit-insert-committed-changes)
  "Hook run to insert section into a `multi-magit-status' buffer."
  :group 'multi-magit
  :type 'hook)

(defface multi-magit-repo-heading
  '((((class color) (background light)) :inherit magit-section-heading :box t)
    (((class color) (background  dark)) :inherit magit-section-heading :box t))
  "Face for repository headings."
  :group 'multi-magit-faces)

(defface multi-magit-branch-heading
  '((t :inherit magit-branch-current))
  "Face for the current branch in repository headings."
  :group 'multi-magit-faces)

(define-obsolete-variable-alias 'multi-magit-repo-header-section-map
  'multi-magit-status-section-map "1.0.2")

(defvar multi-magit-status-section-map
  (let ((map (make-sparse-keymap)))
    (define-key map [remap magit-visit-thing] 'multi-magit-repo-visit)
    map)
  "Keymap for `multi-magit-status-section' sections.")

;; Magit puts a section's keymap on its heading line too, over any
;; `keymap' property the heading had.
(defclass multi-magit-status-section (magit-section)
  ((keymap :initform 'multi-magit-status-section-map))
  "A section for a repository in the `multi-magit-status' buffer.")

(defun multi-magit--insert-repo-heading (repo-name)
  "Insert a section heading with REPO-NAME and its current branch."
  (let* ((box (face-attribute 'multi-magit-repo-heading :box nil t))
         ;; The spaces only keep the face's box off the name.
         (repo (propertize (if (memq box '(nil unspecified))
                               repo-name
                             (format " %s " repo-name))
                           'font-lock-face 'multi-magit-repo-heading))
         (branch (--if-let (magit-get-current-branch)
                     (propertize it 'font-lock-face 'multi-magit-branch-heading)
                   (propertize "(detached)" 'font-lock-face 'warning))))
    (magit-insert-heading (concat repo " " branch))))

(defvar multi-magit-status-buffer-name "*Multi-Magit Status*")

(defun multi-magit--around-magit-mode-get-buffers (original-function &rest args)
  "Include the multi-magit status buffer in the result of ORIGINAL-FUNCTION.
This is :around advice for `magit-mode-get-buffers', called with
ARGS.  Include the buffer when the current repository is a selected
one, so that `magit-refresh-all' refreshes it too."
  (let ((buffers (apply original-function args))
        (multi-magit-status-buffer (get-buffer multi-magit-status-buffer-name)))
    ;; `original-function' already returns the status buffer when its
    ;; current repository is the one in question.
    (if (and multi-magit-status-buffer
             (member default-directory multi-magit-selected-repositories)
             (not (memq multi-magit-status-buffer buffers)))
        (cons multi-magit-status-buffer buffers)
        buffers)))

(defcustom multi-magit-refresh-status-buffer t
  "Whether the multi-magit-status buffer is refreshed after running git.

When this variable and `magit-refresh-status-buffer' are both
non-nil, multi-magit's status buffer is automatically refreshed
after running git for side-effects on a selected repository."
  :group 'multi-magit
  :type 'boolean)

(defvar multi-magit--status-refreshed nil
  "Whether the status buffer was refreshed since `magit-pre-refresh-hook'.
`magit-refresh' and `magit-refresh-all' may have refreshed it
already, the former when it is the current buffer and the latter
because `magit-mode-get-buffers' includes it.")

(defun multi-magit--reset-status-refreshed ()
  "Note that the status buffer hasn't been refreshed yet.
This runs in `magit-pre-refresh-hook'.  See
`multi-magit--status-refreshed'."
  (setq multi-magit--status-refreshed nil))

(defun multi-magit--maybe-refresh ()
  "Refresh the multi-magit status buffer if Magit's refresh skipped it.
This runs in `magit-post-refresh-hook'.  Refresh only when
`magit-refresh-status-buffer' and `multi-magit-refresh-status-buffer'
are non-nil, the current repository is a selected one and the buffer
is shown in a window."
  (--when-let (and magit-refresh-status-buffer
                   multi-magit-refresh-status-buffer
                   (not multi-magit--status-refreshed)
                   (member default-directory multi-magit-selected-repositories)
                   (get-buffer multi-magit-status-buffer-name))
    ;; `multi-magit-status' refreshes the buffer when it displays it.
    (when (get-buffer-window it t)
      (multi-magit--refresh-status it))))

(defun multi-magit--enable-status-refresh ()
  "Make Magit refresh the `multi-magit-status' buffer.
After git runs for side-effects on a selected repository, Magit then
refreshes that buffer too.  `multi-magit-status-mode' calls this, and
`multi-magit--disable-status-refresh' undoes it when the buffer is
killed."
  (advice-add 'magit-mode-get-buffers
              :around #'multi-magit--around-magit-mode-get-buffers)
  (add-hook 'magit-pre-refresh-hook #'multi-magit--reset-status-refreshed)
  (add-hook 'magit-post-refresh-hook #'multi-magit--maybe-refresh))

(defun multi-magit--disable-status-refresh ()
  "Undo `multi-magit--enable-status-refresh'."
  (advice-remove 'magit-mode-get-buffers
                 #'multi-magit--around-magit-mode-get-buffers)
  (remove-hook 'magit-pre-refresh-hook #'multi-magit--reset-status-refreshed)
  (remove-hook 'magit-post-refresh-hook #'multi-magit--maybe-refresh))

(defun multi-magit--set-current-repo ()
  "Set `default-directory' to the repository at point.
If point is not in a repository's section, use the first selected
repository."
  (let ((repo (or (multi-magit--current-repo)
                  (cl-first multi-magit-selected-repositories))))
    (setq default-directory repo)
    (setq magit--default-directory repo)))

;; Similar to `magit-list-repos-uniquify' but the resulting alist maps
;; repo paths to repo names not the other way around.
(defun multi-magit--uniquify-repo-names (alist)
  "Return an alist mapping repo paths to unique repo names.
ALIST maps repo names to repo paths."
  (let ((result nil)
        (name->repos (make-hash-table :test 'equal)))
    (cl-loop for (name . repo) in alist
             do (puthash name
                         (cons repo (gethash name name->repos))
                         name->repos))
    (maphash
     (lambda (key value)
       (if (= (length value) 1)
           (push (cons (car value) key) result)
           (setq result
                 (append (multi-magit--uniquify-repo-names
                          (--map (cons (concat
                                        key "\\"
                                        (file-name-nondirectory
                                         (directory-file-name
                                          (substring it 0 (- (1+ (length key)))))))
                                       it)
                                 value))
                         result))))
     name->repos)
    result))

(defun multi-magit--selected-repo-names ()
  "Return unique names for the selected repositories, in the same order."
  (let ((repo->name (multi-magit--uniquify-repo-names
                     (--map (cons (file-name-nondirectory (directory-file-name it)) it)
                            multi-magit-selected-repositories))))
    (--map (cdr (assoc it repo->name))
           multi-magit-selected-repositories)))

(defun multi-magit-status-refresh-buffer ()
  "Insert the sections of the `multi-magit-status' buffer.
This is the refresh function of `multi-magit-status-mode', which
`magit-refresh-buffer' calls."
  (setq multi-magit--status-refreshed t)
  (magit-insert-section (multi-magit-toplevel)
    (cl-loop for repo in multi-magit-selected-repositories
             for repo-name in (multi-magit--selected-repo-names)
             for first = t then nil
             do (let ((default-directory repo)
                      (magit--default-directory repo))
                  (unless first
                    ;; In place of the blank line that ends the previous
                    ;; repository, which belongs to its last section.
                    (when (looking-back "\n\n" (- (point) 2))
                      (delete-char -1))
                    (insert "\n"))
                  (magit-insert-section (multi-magit-status-section repo)
                    (multi-magit--insert-repo-heading repo-name)
                    (magit-run-section-hook 'multi-magit-status-sections-hook))))))

(defun multi-magit--refresh-status (buffer &optional created)
  "Refresh the `multi-magit-status' BUFFER.
CREATED is non-nil when BUFFER was just created."
  (with-current-buffer buffer
    (multi-magit--set-current-repo)
    ;; As for any Magit buffer: besides inserting the sections,
    ;; `magit-refresh-buffer' gives them their initial visibility,
    ;; keeps point on its section and runs `magit-refresh-buffer-hook'.
    (magit-refresh-buffer created)))

;;;###autoload
(defun multi-magit-status ()
  "Show the status of all selected repositories in a single buffer.
The repositories are those in `multi-magit-selected-repositories'."
  (interactive)
  (if (null multi-magit-selected-repositories)
      (when (y-or-n-p "`multi-magit-selected-repositories' is empty.  Would you \
like to select some using `multi-magit-list-repositories'? ")
        (multi-magit-list-repositories))
    (let* ((buffer (get-buffer-create multi-magit-status-buffer-name))
           (created (with-current-buffer buffer
                      (unless (derived-mode-p 'multi-magit-status-mode)
                        (multi-magit-status-mode)
                        (add-hook 'post-command-hook
                                  #'multi-magit--set-current-repo nil :local)
                        t))))
      ;; Display the buffer before refreshing it, as `magit-setup-buffer'
      ;; does.  To keep point, refreshing a buffer that no window shows
      ;; makes the selected window show it for a moment, and
      ;; `display-buffer' then takes that window for one that showed it.
      (magit-display-buffer buffer)
      (multi-magit--refresh-status buffer created))))

;;;; Magit-status Sections

(defvar multi-magit-repo-section-map
  (let ((map (make-sparse-keymap)))
    (unless (featurep 'jkl)
      (define-key map "\C-j"   'multi-magit-repo-visit))
    (define-key map [C-return] 'multi-magit-repo-visit)
    (define-key map [remap magit-visit-thing] 'multi-magit-repo-visit)
    map)
  "Keymap for `multi-magit-repo-section' sections.")

(defclass multi-magit-repo-section (magit-section)
  ((keymap :initform 'multi-magit-repo-section-map))
  "A section for a repository in `multi-magit-insert-repos-overview'.")

(defun multi-magit-repo-visit (repo &optional _other-window)
  "Visit REPO by calling `magit-status' on it."
  (interactive (list (magit-section-value-if
                      '(multi-magit-repo-section multi-magit-status-section))
                     current-prefix-arg))
  (when repo
    (magit-status-setup-buffer repo)))

;;;###autoload
(defun multi-magit-insert-repos-overview ()
  "Insert sections for all selected repositories."
  (when multi-magit-selected-repositories
    (let* ((repos multi-magit-selected-repositories)
           (repo-names (multi-magit--selected-repo-names))
           (path-format (format "%%-%is "
                                (min (apply #'max (mapcar #'length repo-names))
                                     (/ (window-width) 2))))
           (branch-format (format "%%-%is " (min 25 (/ (window-width) 3)))))
      (magit-insert-heading (format "%s (%d)"
                                    (propertize "Selected repositories"
                                                'font-lock-face 'magit-section-heading)
                                    (length repos)))
      (cl-loop for repo in repos
               for repo-name in repo-names
               do (let ((default-directory repo))
                    (magit-insert-section (multi-magit-repo-section repo t)
                      (insert (propertize (format path-format repo-name)
                                          'font-lock-face 'magit-diff-file-heading))
                      (insert (format branch-format
                                      (--if-let (magit-get-current-branch)
                                          (propertize it 'font-lock-face 'magit-branch-local)
                                        (propertize "(detached)" 'font-lock-face 'warning))))
                      (insert (mapconcat
                               #'identity
                               (remove nil
                                       (list (--when-let (magit-untracked-files)
                                               (format "%d untracked" (length it)))
                                             (--when-let (magit-unstaged-files)
                                               (format "%d unstaged" (length it)))
                                             (--when-let (magit-staged-files)
                                               (format "%d staged" (length it)))))
                               ", "))
                      (insert "\n"))))))
  (insert "\n"))

(defun multi-magit-unload-function ()
  "Remove multi-magit's advice on Magit functions, for `unload-feature'.
`unload-feature' itself removes multi-magit's functions from hooks."
  (advice-remove 'magit-process-finish
                 #'multi-magit--after-magit-process-finish)
  (advice-remove 'magit-process-setup
                 #'multi-magit--around-magit-process-setup)
  (advice-remove 'magit-mode-get-buffers
                 #'multi-magit--around-magit-mode-get-buffers)
  ;; Let `unload-feature' do the rest of the unloading.
  nil)

(provide 'multi-magit)
;;; multi-magit.el ends here
