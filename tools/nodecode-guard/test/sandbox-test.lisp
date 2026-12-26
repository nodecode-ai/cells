;;;; sandbox-test.lisp --- what a deletion names, and what a command can reach.
;;;;
;;;; SPDX-License-Identifier: MIT
;;;;
;;;; The incident these hold: 2026-12-25, a test script whose last line was
;;;; `rm -rf $D/cache $D/home $D/tmp' ran with D empty and deleted ~/.config.
;;;; The files here stand under a scratch home, never the runner's own; the
;;;; box tests run real commands and are passed over where bubblewrap cannot.

(in-package #:nodecode.test)

(defmacro with-guard-home ((home) &body body)
  "BODY with HOME, a fresh directory below the runner's cache, as the guard's
home directory: files in .config, .ssh, proj (a repository) and other."
  `(call-with-guard-home (lambda (,home) ,@body)))

(defun guard-home-files (home)
  "The files under HOME, by their names below it, sorted."
  (sort (loop for file in (split-lines (nlk:trimmed (uiop:run-program (list "find" home "-type" "f") :output :string)))
              collect (subseq file (1+ (length home))))
        #'string<))

(defun split-lines (text) (remove "" (uiop:split-string text :separator '(#\Newline)) :test #'string=))

(defparameter +guard-home-files+
  '(".config/app/settings" ".ssh/id" "other/b" "proj/.git/HEAD" "proj/a"))

(defun call-with-guard-home (thunk)
  ;; not under /tmp: a box leaves /tmp writable
  (let* ((root (format nil "~a.cache/guard-test-~36r" (uiop:native-namestring (user-homedir-pathname))
                       (random (expt 36 8) (make-random-state t))))
         (home (format nil "~a/home/me" root)))
    (unwind-protect
         (progn
           (dolist (file +guard-home-files+)
             (let ((path (uiop:parse-native-namestring (format nil "~a/~a" home file))))
               (ensure-directories-exist path)
               (with-open-file (out path :direction :output) (write-line "x" out))))
           (let ((nodecode-guard::*home* (string-right-trim "/" (uiop:native-namestring (truename home)))))
             (funcall thunk nodecode-guard::*home*)))
      (uiop:run-program (list "rm" "-rf" "--" root) :ignore-error-status t))))

;;; --- which paths a deletion names -------------------------------------------

(deftest guard-deletion-reads-every-path (with-cell-stop ((guard-start)))
  (with-guard-home (home)
    (dolist (case '(("rm -rf /cache /home /tmp" "rm-critical")
                    ("rm -rf build /usr" "rm-critical")
                    ("rm -rf -- ~" "rm-critical")
                    ("rm -rf ~/proj/../.." "rm-critical")
                    ("cd / && rm -rf home" "rm-critical")
                    ("rm -rf ~/.config" "rm-protected")
                    ("rm -rf /home/someone/.ssh" "rm-protected")
                    ("cd ~/.config && rm -rf app" "rm-protected")
                    ("X=~/.config; rm -rf \"$X/app\"" "rm-protected")
                    ("rm -rf $D/cache $D/home $D/tmp" "rm-empty-variable")
                    ("D=$(ls -d /tmp/none.* | tail -n 1)
rm -rf $D/cache $D/home $D/tmp" "rm-empty-variable")
                    ("for d in a b; do rm -rf $OUT/$d; done" "rm-empty-variable")
                    ("bash -c 'cd / && rm -rf home'" "rm-critical")
                    ("ssh -p 22 box 'rm -rf ~'" "rm-critical")
                    ("ssh box bash -s <<'E'
rm -rf /srv
E" "rm-critical")
                    ("find ~ -name x -delete" "rm-critical")
                    ("find ~/.ssh -type f -exec rm {} +" "rm-protected")
                    ("nohup setsid timeout 5 rm -rf ~/.config &" "rm-protected")))
      (destructuring-bind (command rule) case
        (let ((refusal (nodecode-guard::deletion-refusal command home)))
          (is (and refusal (search (format nil "rule ~a " rule) refusal))
              (format nil "~a: ~a, got ~a" rule command refusal)))))))

(deftest guard-deletion-lets-cleaning-up-pass (with-cell-stop ((guard-start)))
  (with-guard-home (home)
    (dolist (command '("rm -rf /tmp/x ~/.cache/y"
                       "cd ~/proj && rm -rf build dist/*"
                       "D=/tmp/x; rm -rf $D/cache $D/home"
                       "T=$(mktemp -d); rm -rf \"$T/a\""
                       "rm -rf \"${D:?}/home\""
                       "rm -rf ${D:-/tmp/d}/home"
                       "for f in *.o; do rm -f $f; done"
                       "cd ~/proj && find . -name '*.o' -delete"
                       "find /tmp/x -delete"
                       "ssh box 'rm -rf ~/work/x ~/.cache/z'"
                       "echo 'rm -rf ~/.config'"
                       "git commit -m 'no more rm -rf /home'"
                       "ls # rm -rf /home"
                       "cat > /tmp/x.sh <<'E'
rm -rf /home
E"
                       "rm -f a 2>/dev/null"))
      (is (null (nodecode-guard::deletion-refusal command home))
          (format nil "passes: ~a, got ~a" command (nodecode-guard::deletion-refusal command home))))))

(deftest guard-cell-keeps-its-own-settings-a-persons (with-cell-stop ((guard-start)))
  (dolist (form '("(config-set '(\"guard\" \"sandbox\") nil)"
                  "(nodecode-guard::allow-write \"~/.config\" nil)"
                  "(push (cons \"/x\" 1) nodecode-guard::*grants*)"))
    (is (stringp (guard-verdict form)) form))
  (is (eq :allowed (guard-verdict "(config-set '(\"theme\") \"dark\")"))))

;;; --- which folders a command may write --------------------------------------

(deftest guard-sandbox-never-opens-home (with-cell-stop ((guard-start)))
  (with-guard-home (home)
    (flet ((opened (command &optional (directory home))
             (remove-if-not (lambda (folder) (nodecode-guard::within-p folder home))
                            (nodecode-guard::writable-folders command directory)))
           (in (name) (format nil "~a/~a" home name)))
      (is (null (opened "make")) "a session opened on home opens nothing of it")
      (is (null (opened "cd ~ && make")))
      (is (null (opened "cd / && make")))
      (is (null (opened "cd ~/.config && make")) "a dot folder is the person's to open")
      (is (null (opened "cd $NOWHERE_SET && make")))
      (is (equal (list (in "proj")) (opened "cd ~/proj && make")))
      (is (equal (list (in "proj")) (opened "make" (in "proj/.git"))) "up to the repository's root")
      (is (equal (list (in "other")) (opened "git -C ~/other status")))
      (is (equal (list (in "other"))
                 (nodecode-guard:writing ("~/other") (opened "true"))))
      (signals-error error (nodecode-guard:writing ("~") t))
      (signals-error error (nodecode-guard:writing ("~/.ssh") t)))))

(deftest guard-sandbox-opens-what-a-person-allows (with-cell-stop ((guard-start "sandbox" t)))
  (with-guard-home (home)
    (let ((nodecode-guard::*grants* '()) (config (format nil "~a/.config" home)))
      (is (search "open to commands for 5 minutes" (nodecode-guard::allow-write "~/.config 5" nil)))
      (is (member config (nodecode-guard::writable-folders "true" home) :test #'string=))
      (is (null (nodecode-guard::deletion-refusal "rm -rf ~/.config/app" home)))
      (nodecode-guard::allow-write "off" nil)
      (is (not (member config (nodecode-guard::writable-folders "true" home) :test #'string=)))
      (is (search "Not the whole home" (nodecode-guard::allow-write "~" nil))))))

;;; --- the box itself ---------------------------------------------------------

(defun guard-box-p ()
  "Whether this machine can make a box."
  (ignore-errors (uiop:run-program '("bwrap" "--dev-bind" "/" "/" "true")) t))

(defun guard-boxed (command directory)
  "COMMAND run by bash in the box it would get in DIRECTORY => its output."
  (uiop:run-program (nodecode-guard::sandboxed-argv (list "bash" "-c" command)
                                                  (nodecode-guard::writable-folders command directory))
                    :directory directory :output :string :error-output :output :ignore-error-status t))

(deftest guard-sandbox-holds-the-incident (with-cell-stop ((guard-start "sandbox" t)))
  (when (guard-box-p)
    (with-guard-home (home)
      (let ((script (format nil "~a/other/suites.sh" home)) (root (subseq home 0 (search "/home/me" home))))
        (with-open-file (out script :direction :output)
          ;; ROOT stands for the / the empty variable left
          (format out "D=$(ls -d /nowhere/rui.* 2>/dev/null | tail -n 1)~%rm -rf ~a$D/cache ~:*~a$D/home ~:*~a$D/tmp~%" root))
        (let ((before (guard-home-files home)))
          (guard-boxed (format nil "bash ~a" script) home)
          (is (equal before (guard-home-files home)) "from home, nothing is deleted")
          (guard-boxed (format nil "nohup setsid bash ~a >/dev/null 2>&1 & wait" script) home)
          (is (equal before (guard-home-files home)) "nor by what the command leaves in the background")
          (guard-boxed (format nil "cd ~~/proj && HOME=~a bash ~a" home script) home)
          (let ((left (remove-if (lambda (file) (uiop:string-prefix-p "proj/" file)) (guard-home-files home)))
                (rest (remove-if (lambda (file) (uiop:string-prefix-p "proj/" file)) before)))
            (is (equal rest left) "from a project, no more than the project")))))))

(deftest guard-sandbox-lets-the-project-be-written (with-cell-stop ((guard-start "sandbox" t)))
  (when (guard-box-p)
    (with-guard-home (home)
      (let ((scratch (format nil "~a/.cache/run" home)))
        (uiop:run-program (list "mkdir" "-p" scratch))
        (guard-boxed (format nil "cd ~a && echo x > f && cd / && rm -rf ~:*~a" scratch) home)
        (let ((there (uiop:directory-exists-p (uiop:ensure-directory-pathname scratch))))
          (is (null there) "a scratch folder a command works in is its to delete")))
      (let ((said (guard-boxed (format nil "cd ~a/proj && echo new > made && rm a && echo done" home) home)))
        (is (search "done" said) said))
      (is (member "proj/made" (guard-home-files home) :test #'string=))
      (is (search "Read-only file system" (guard-boxed (format nil "cd ~a/proj && echo no > ../.config/app/settings" home) home))))))

;;; --- a call, whole --------------------------------------------------------

(defun guard-eval (form)
  "What the eval tool answers FORM, text."
  (nle::message-content
   (execute-wire-call "call-guard-box" "eval" (nlk:encode-json-object (nlk:json-object "form" form)))))

(defun call-published (home thunk)
  "THUNK with the running hooks, and HOME as the guard's home, the global values:
a test holds both in bindings of its own thread, and a call evaluates on
another one."
  (let ((hooks (sb-ext:symbol-global-value 'nle:*hooks*))
        (was (sb-ext:symbol-global-value 'nodecode-guard::*home*)))
    (unwind-protect
         (progn (setf (sb-ext:symbol-global-value 'nle:*hooks*) nle:*hooks*
                      (sb-ext:symbol-global-value 'nodecode-guard::*home*) home)
                (funcall thunk))
      (setf (sb-ext:symbol-global-value 'nle:*hooks*) hooks
            (sb-ext:symbol-global-value 'nodecode-guard::*home*) was))))

(deftest guard-sandbox-binds-what-a-call-runs-and-writes ()
  (when (guard-box-p)
    (with-guard-home (home)
      (with-cell-stop ((guard-start "sandbox" t))
        (call-published home (lambda (&aux (before (guard-home-files home)))
          (flet ((held (form what &optional (says "nodecode-guard"))
                   (let ((said (guard-eval form)))
                     (is (search says said) (format nil "~a says who held it: ~a" what said))
                     (is (equal before (guard-home-files home)) (format nil "~a deletes nothing" what)))))
            ;; the text hides each path from the rules, so what holds is the box
            (held (format nil "(let ((it (reverse ~s))) (sh (concatenate 'string \"rm -rf \" (reverse it) \"/other\")))" home)
                  "sh")
            (held (format nil "(uiop:run-program (list \"/bin/r\" \"x\") :ignore-error-status t :output :string) (uiop:run-program (format nil \"r~~a -rf ~a/other\" #\\m) :ignore-error-status t :output :string :error-output :output)" home)
                  "run-program" "Read-only file system")
            (held (format nil "(delete-file ~s)" (format nil "~a/.config/app/settings" home)) "delete-file")
            (held (format nil "(uiop:delete-directory-tree (uiop:ensure-directory-pathname ~s) :validate t)"
                          (format nil "~a/.config" home))
                  "delete-directory-tree")
            (held (format nil "(write-file ~s \"no\")" (format nil "~a/.config/app/settings" home)) "write-file"))
          (is (search "in-project" (guard-eval (format nil "(sh \"cd ~a/proj && echo in-project > a && cat a\")" home))))
          (is (search "named" (guard-eval (format nil "(nodecode-guard:writing (~s) (sh \"echo named > ~a/other/b && cat ~:*~a/other/b\"))"
                                                  (format nil "~a/other" home) home))))))))
    (is (search "7" (guard-eval "(sh \"echo $((3+4))\")")) "and stopped, the cell leaves sh as it was")))

(deftest guard-sandbox-keeps-a-protected-folder-in-an-open-one ()
  (when (guard-box-p)
    (with-guard-home (home)
      (uiop:run-program (list "mkdir" "-p" (format nil "~a/proj/keys" home)))
      (with-cell-stop ((guard-start "sandbox" t "protected" (vector "~/proj/keys")))
        (is (search "Read-only file system" (guard-boxed (format nil "cd ~a/proj && touch b && touch keys/k" home) home)))
        (is (stringp (nodecode-guard::deletion-refusal "cd ~/proj && rm -rf keys" home)))))))
