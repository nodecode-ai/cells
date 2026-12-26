;;;; sandbox.lisp --- a command's home directory is read-only but for its project.
;;;;
;;;; SPDX-License-Identifier: MIT
;;;;
;;;; A rule reads what a command says; this binds what it does. With `sandbox'
;;;; on, every (sh ...) of a call, and every run-program or launch-program the
;;;; call itself writes, runs under bubblewrap: the machine as it is, the
;;;; user's home and every other mounted drive read-only, and these writable:
;;;;
;;;;   scratch     ~/.cache, the package caches, Nodecode's own tmp/
;;;;   the project the folder the command works in, up to its git root: the
;;;;               session's folder, `cd DIR', `git -C DIR', :directory DIR
;;;;   named       (nodecode-guard:writing ("~/other") (sh ...))
;;;;   opened      `writable' in the config, and /allow-write, which a person types
;;;;
;;;; THE HOME DIRECTORY ITSELF IS NEVER WRITABLE, whatever folder a session is
;;;; opened on. The rule every such sandbox starts from -- the folder you are in
;;;; is yours to write -- gives the whole home away to a session opened there.
;;;;
;;;; A child keeps its parent's box: a script, a background job, a program that
;;;; outlives the call. A program's settings open to the command that names them
;;;; (settings.lisp); keys, wallets and browser profiles are a person's to open.
;;;;
;;;; It holds against a mistake, not against intent. What it does not cover: a
;;;; command run on another machine, a program started through the user's service
;;;; manager, a thread the call leaves behind, and files the image writes itself
;;;; other than through the verbs below.

(in-package #:nodecode-guard)

(defvar *plan* nil "(FOLDERS HOLES) the running command may write, while SH runs.")
(defvar *written* '() "The settings opened, unasked, to the running form's writes: a deletion there still asks.")
(defvar *own-run* nil "True while the guard runs a program of its own.")
(defvar *named* '() "The paths opened around the running form: by WRITING, or a person's Allow once.")
(defvar *grants* '() "((FOLDER . EXPIRES) ...): what /allow-write opened, by universal time.")

(defparameter +allow-minutes+ 60 "How long /allow-write opens a folder when it says no time.")

;;; --- which folders ----------------------------------------------------------

(defun expand-folder (folder)
  "FOLDER, as a config or a person writes it, as an absolute path."
  (absolute-path (string-right-trim "/" folder) (home-directory)))

(defun scratch-folders ()
  "What every command may write: caches, and Nodecode's own tmp/."
  (append (mapcar #'expand-folder '("~/.cache" "~/.npm" "~/.cargo/registry" "~/.cargo/git"))
          (list (format nil "~a/tmp" (nodecode-directory)))))

(defun open-grants (&aux (now (get-universal-time)))
  "The folders /allow-write opened whose time has not passed."
  (loop for (folder . expires) in *grants* when (< now expires) collect folder))

(defun opened-folders ()
  "The paths opened: the config's `writable', the grants, and the running form's."
  (append (mapcar #'expand-folder (setting :writable)) (open-grants) *named* *written*))

(defparameter +nodecode-private+
  '("secrets" "backups" "guard-copies" "link" "auth.json" "config.jsonc" "operator-token")
  "What of Nodecode's own home no command writes or deletes.")

(defun protected-path-p (path)
  "Whether PATH is a person's to open: in a dot folder of a home, in a folder
the config protects, or what Nodecode keeps its own records in."
  (cond ((some (lambda (folder) (within-p path folder)) (append (opened-folders) (scratch-folders))) nil)
        ((some (lambda (folder) (within-p path (expand-folder folder))) (setting :protected)) t)
        ((within-p path (nodecode-directory))
         (let ((names (components (subseq path (length (nodecode-directory))))))
           (or (null names)
               (and (member (first names) +nodecode-private+ :test #'string=) t)
               (uiop:string-prefix-p "history.db" (first names))
               (equal '("cells") names))))
        (t (let ((names (under-home path)))
             (and names (char= #\. (char (first names) 0))
                  ;; another account's or machine's caches are as open as ours
                  (not (member (first names) '(".cache" ".npm") :test #'string=))
                  (not (and (equal ".nodecode" (first names)) (equal "tmp" (second names)))))))))

(defun cell-folder-p (path)
  "Whether PATH is one cell's whole folder: a project to work in, whose deletion
takes what the organism learned with it."
  (let ((cells (format nil "~a/cells" (nodecode-directory))))
    (and (within-p path cells) (null (rest (components (subseq path (length cells))))))))

(defun real-folder (path)
  "PATH with its links resolved when it is a folder that is there, or NIL."
  (let ((there (and path (ignore-errors
                          (uiop:directory-exists-p (uiop:parse-native-namestring path :ensure-directory t))))))
    (and there (let ((name (string-right-trim "/" (uiop:native-namestring (truename there)))))
                 (if (string= name "") "/" name)))))

(defun git-folders (folder)
  "FOLDER's git root and, for a worktree, the repository it belongs to; NIL when
FOLDER is in no repository below home."
  (loop with home = (home-directory)
        for at = folder then (subseq at 0 (max 1 (position #\/ at :from-end t)))
        until (within-p home at)
        do (let ((mark (uiop:parse-native-namestring (format nil "~a/.git" at))))
             (cond ((uiop:directory-exists-p (uiop:ensure-directory-pathname mark)) (return (list at)))
                   ((uiop:file-exists-p mark)
                    ;; "gitdir: /repo/.git/worktrees/NAME"
                    (let* ((line (ignore-errors (uiop:read-file-line mark)))
                           (cut (and line (search "/.git/" line)))
                           (start (and line (position #\/ line))))
                      (return (if (and cut start (< start cut))
                                  (list at (subseq line start (+ cut 5)))
                                  (list at)))))))))

(defun project-folders (folder)
  "The folders working in FOLDER opens: its repository, else itself. NIL for the
home directory, a folder above it, and one that is a person's to open."
  (let ((real (real-folder folder)))
    (when (and real (not (within-p (home-directory) real)) (not (protected-path-p real)))
      (remove-if #'protected-path-p (or (git-folders real) (list real))))))

(defun named-folders (command directory)
  "The folders COMMAND, run in DIRECTORY, says it works in."
  (let ((folders (list directory)))
    (walk-commands
     command
     (lambda (name operands at remote)
       (unless remote
         (cond ((member name '("cd" "pushd") :test #'string=) (push at folders))
               ((member name '("git" "make") :test #'string=)
                (loop for (option to) on (mapcar #'car operands)
                      when (and to (string= option "-C")) do (push (absolute-path to at) folders))))))
     :directory directory)
    (remove nil folders)))

(defun writable-folders (command directory)
  "Every folder COMMAND, run in DIRECTORY, may write, the ones that are there;
one inside another is the other's, so a command can delete it."
  (let ((folders (remove-duplicates
                  (remove nil (append (mapcar #'real-folder (append (scratch-folders) (opened-folders)))
                                      (mapcan #'project-folders (named-folders command directory))))
                  :test #'string=)))
    ;; a folder with a mount of its own cannot be removed, busy
    (remove-if (lambda (folder)
                 (some (lambda (other) (and (string/= folder other) (within-p folder other))) folders))
               folders)))

(defun closed-folders (folders)
  "The config's protected folders that lie in one of FOLDERS and were not opened."
  (loop with opened = (opened-folders)
        for folder in (mapcar #'real-folder (mapcar #'expand-folder (setting :protected)))
        when (and folder
                  (some (lambda (open) (within-p folder open)) folders)
                  (notany (lambda (open) (within-p folder open)) opened))
          collect folder))

;;; --- the box ----------------------------------------------------------------

(defun unescaped (field)
  "FIELD of the mounts table with its octal escapes, a space's \\040, read back."
  (cl-ppcre:regex-replace-all "\\\\([0-7]{3})" field
                              (lambda (match digits)
                                (declare (ignore match))
                                (string (code-char (parse-integer digits :radix 8))))
                              :simple-calls t))

(defun mounted-drives ()
  "Where this machine's own and remote drives are mounted, the root left out."
  (sort (remove-duplicates
         (loop for line in (ignore-errors (uiop:read-file-lines #p"/proc/self/mounts"))
               for (source mounted type) = (uiop:split-string line :separator " ")
               for at = (and mounted (unescaped mounted))
               when (and type (string/= at "/")
                         (or (uiop:string-prefix-p "/dev/" source)
                             (member type '("nfs" "nfs4" "cifs" "fuse.sshfs" "fuse.rclone") :test #'string=))
                         (ignore-errors (sb-posix:access at (logior sb-posix:r-ok sb-posix:x-ok)) t))
                 collect at)
         :test #'string=)
        #'< :key #'length))

(defun parent-folder (path) (subseq path 0 (max 1 (position #\/ path :from-end t))))

(defun writable-holes (folders &optional deletions)
  "The paths opened that no writable folder holds and are none themselves: a
file, one not there yet, and DELETIONS."
  (remove-if (lambda (path) (some (lambda (folder) (within-p path folder)) folders))
             (remove-duplicates (append deletions (remove-if #'real-folder (opened-folders))) :test #'string=)))

(defun hole-binds (parent holes)
  "HOLES, paths in PARENT, free to write, replace and delete: PARENT writable, and
everything else in it read-only."
  ;; A path with a mount of its own cannot be renamed over or removed, busy.
  (when (real-folder parent)
    (list* "--bind" parent parent
           (loop for entry in (folder-entries parent)
                 unless (member entry holes :test #'string=)
                   append (list "--ro-bind" entry entry)))))

(defun ssh-binds ()
  "What keeps ssh working and its keys whole: ~/.ssh takes a new file, which is
where a shared connection's socket is made, and every file in it stays as it is."
  (let ((folder (format nil "~a/.ssh" (home-directory))))
    (when (real-folder folder)
      (list* "--bind" folder folder
             (loop for entry in (folder-entries folder)
                   append (list "--ro-bind" entry entry))))))

(defun folder-entries (folder)
  "The regular files and folders in FOLDER, as native names."
  (let ((entries '()))
    (ignore-errors
     (sb-impl::map-directory
      (lambda (path) (push (string-right-trim "/" (uiop:native-namestring path)) entries))
      (uiop:parse-native-namestring folder :ensure-directory t)
      :files t :directories t :classify-symlinks nil))
    (remove-if-not (lambda (entry)
                     (let ((mode (ignore-errors (sb-posix:stat-mode (sb-posix:lstat entry)))))
                       (and mode (member (logand mode sb-posix:s-ifmt) (list sb-posix:s-ifreg sb-posix:s-ifdir)))))
                   (nreverse entries))))

(defun sandboxed-argv (argv folders &optional holes)
  "ARGV run with home and every drive read-only, FOLDERS writable, and HOLES, the
single paths WRITABLE-HOLES answers."
  (let ((box (or (nlk::executable-on-path "bwrap")
                 (error "nodecode-guard: guard.sandbox is on and bubblewrap is not installed, so no command ~
                         runs: install the bubblewrap package, or turn guard.sandbox off")))
        (home (home-directory)))
    (append (list (if (pathnamep box) (uiop:native-namestring box) box) "--dev-bind" "/" "/")
            (loop for drive in (mounted-drives) append (list "--ro-bind" drive drive))
            (list "--ro-bind" home home)
            ;; the home's own files first: what is laid over them comes after
            (when (member home holes :key #'parent-folder :test #'string=) (hole-binds home holes))
            (ssh-binds)
            (loop for parent in (sort (remove home (remove-duplicates (mapcar #'parent-folder holes) :test #'string=)
                                              :test #'string=)
                                      #'< :key #'length)
                  append (hole-binds parent holes))
            (loop for folder in (sort (copy-list folders) #'< :key #'length)
                  append (list "--bind" folder folder))
            (loop for folder in (closed-folders folders) append (list "--ro-bind" folder folder))
            ;; In a user namespace the system's own files are nobody's, and ssh
            ;; refuses to read an included config that is not root's.
            (when (real-folder "/etc/ssh/ssh_config.d") (list "--tmpfs" "/etc/ssh/ssh_config.d"))
            (list "--")
            argv)))

;;; --- the running evaluation -------------------------------------------------

(defun running-process ()
  "The evaluation running on this thread, or NIL."
  ;; Read by name: the variable is the core's own, not one it exports.
  (let ((variable (find-symbol "*CURRENT-EXEC-PROCESS*" '#:nodecode.evolved)))
    (and variable (boundp variable) (symbol-value variable))))

(defun running-call ()
  "The text of the evaluation running on this thread, or NIL outside one."
  (let ((reader (find-symbol "EXEC-PROCESS-COMMAND" '#:nodecode.evolved)) (process (running-process)))
    (when process
      (or (and reader (fboundp reader) (ignore-errors (funcall reader process))) ""))))

(defun session-directory ()
  "The running session's folder, or this process's own."
  (let ((reader (find-symbol "AMBIENT-SESSION-DIRECTORY" '#:nodecode.evolved)))
    (or (and reader (ignore-errors (funcall reader))) (uiop:native-namestring (uiop:getcwd)))))

(defun native-directory (directory)
  (let ((folder (or directory (session-directory))))
    (absolute-path (if (pathnamep folder) (uiop:native-namestring folder) folder) (home-directory))))

(defun short-name (path)
  (let ((home (home-directory)))
    (if (within-p path home) (concatenate 'string "~" (subseq path (length home))) path)))
