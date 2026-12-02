;;;; run.lisp --- the URL check, the job, and one run of driver.mjs.
;;;;
;;;; SPDX-License-Identifier: MIT
;;;;
;;;; Every tool call is one job: the cell checks the URL (http or https only,
;;;; and a host allowed_hosts lets in when that list is set), writes the job
;;;; as JSON on node's stdin, and node runs driver.mjs, this cell's own
;;;; script, which opens the page in a fresh headless browser and prints one
;;;; JSON line. The run is bounded twice: the driver stops itself 15 seconds
;;;; past timeout_seconds, and the cell kills it 30 seconds past.

(in-package #:nodecode-playwright)

(defun blank-p (value)
  "True when VALUE is no string, or one with nothing but blanks."
  (not (and (stringp value) (plusp (length (nlk:trimmed value))))))

(defun url-host (url)
  "The host of URL, an http or https URL, in lower case: no user, no port,
 an IPv6 address without its brackets."
  (let* ((start (+ 3 (search "://" url)))
         (end (or (position-if (lambda (c) (find c "/?#")) url :start start) (length url)))
         (authority (subseq url start end))
         (authority (subseq authority (1+ (or (position #\@ authority :from-end t) -1)))))
    (string-downcase
     (if (and (plusp (length authority)) (char= #\[ (char authority 0)))
         (subseq authority 1 (or (position #\] authority) (length authority)))
         (subseq authority 0 (or (position #\: authority) (length authority)))))))

(defun host-allowed-p (host)
  "True when allowed_hosts is empty, or names HOST, or holds a *.domain HOST
 is under. A *.domain entry covers the names under the domain, not the
 domain itself."
  (let ((rules (setting :allowed-hosts)))
    (or (null rules)
        (some (lambda (rule)
                (let ((rule (string-downcase (string-trim "[]" (nlk:trimmed rule)))))
                  (if (uiop:string-prefix-p "*." rule)
                      (and (> (length host) (1- (length rule)))
                           (uiop:string-suffix-p host (subseq rule 1)))
                      (string= host rule))))
              rules))))

(defun checked-url (url)
  "URL, trimmed, when it is an http or https URL with a host allowed_hosts
 lets in; refused with words otherwise."
  (let ((url (nlk:trimmed (or url ""))))
    (unless (and (or (uiop:string-prefix-p "http://" (string-downcase url))
                     (uiop:string-prefix-p "https://" (string-downcase url)))
                 (plusp (length (url-host url))))
      (fail "only http:// and https:// URLs are opened (file:, data:, javascript: and the browser's own pages are not); it read ~s" (nlk:clip url 200)))
    (when (find-if (lambda (c) (or (char<= c #\Space) (char= c #\Rubout))) url)
      (fail "the URL has a space or a control character in it; encode it (%20)"))
    (let* ((start (+ 3 (search "://" url)))
           (authority (subseq url start (or (position-if (lambda (c) (find c "/?#")) url :start start) (length url)))))
      ;; A browser reads a backslash as a slash and drops user@ from the
      ;; host; refusing both keeps the host checked here the host opened.
      (when (find #\\ url)
        (fail "the URL has a backslash in it; write / or encode it (%5C)"))
      (when (find #\@ authority)
        (fail "the URL carries a user name (user@host); open the host without it")))
    (unless (host-allowed-p (url-host url))
      (fail "~a is not in the playwright section's allowed_hosts (~{~a~^, ~})" (url-host url) (setting :allowed-hosts)))
    url))

(defun module-path ()
  "The section's module_path with a leading ~/ expanded, or NIL."
  (let ((path (nlk:trimmed (or (setting :module-path) ""))))
    (cond ((string= path "") nil)
          ((uiop:string-prefix-p "~/" path)
           (namestring (merge-pathnames (subseq path 2) (user-homedir-pathname))))
          (t path))))

(defun driver-path ()
  "driver.mjs, the script node runs, beside this file."
  (namestring (asdf:system-relative-pathname "nodecode-playwright" "driver.mjs")))

(defparameter *run* 'run-driver
  "How a tool runs the driver: (funcall *RUN* ARGV INPUT) => (values STDOUT
STDERR STATUS), STATUS an exit code or :TIMEOUT.")

(defun run-driver (argv input)
  "Run ARGV with INPUT on stdin to completion or 30 seconds past the
section's timeout_seconds, whichever comes first."
  (handler-case (nlk:run-bounded argv :seconds (+ 30 (setting :timeout-seconds)) :input input)
    (error (condition)
      (values nil (format nil "~a could not be run: ~a" (first argv) condition) 127))))

(defun job (action &rest fields)
  "The JSON job for ACTION: the section's browser, timeout, limits and
allowed hosts, and FIELDS, a plist of further keys (strings) and values;
a NIL value is left out."
  (let ((pairs (list "action" action
                     "browser" (setting :browser)
                     "timeout_ms" (* 1000 (setting :timeout-seconds))
                     "max_chars" (setting :max-chars)
                     "width" (setting :viewport-width)
                     "height" (setting :viewport-height)
                     "allowed_hosts" (coerce (setting :allowed-hosts) 'simple-vector))))
    (let ((module (module-path)))
      (when module (setf pairs (append pairs (list "module_path" module)))))
    (loop for (key value) on fields by #'cddr
          when value do (setf pairs (append pairs (list key value))))
    (nlk:encode-json-object (apply #'nlk:make-json-object pairs))))

(defun failure-words (kind message answer)
  "Words for a driver answer of KIND that did not succeed."
  (cond ((equal kind "missing-module")
         (format nil "Playwright is not installed where this cell looks~@[ (~{~a~^, ~})~]. Install it with `npm install -g playwright` and then `npx playwright install chromium`, or run `npm install playwright` in a folder and name that folder in the playwright section's module_path."
                 (let ((searched (gethash "searched" answer)))
                   (and (vectorp searched) (coerce searched 'list)))))
        ((equal kind "missing-browser")
         (format nil "~a. Run `npx playwright install ~a` (on Linux, `npx playwright install --with-deps ~:*~a` also installs the system libraries the browser needs)."
                 message (setting :browser)))
        ((equal kind "timeout")
         (format nil "~a (the playwright section's timeout_seconds is ~d)" message (setting :timeout-seconds)))
        (t message)))

(defun drive (action &rest fields)
  "Run one job of ACTION with FIELDS => the driver's answer, a hash table
with ok true; refused with words when the job could not run or failed."
  (multiple-value-bind (out err status)
      (funcall *run* (list (setting :node) "--no-warnings" (driver-path)) (apply #'job action fields))
    (let* ((line (car (last (remove-if #'blank-p (uiop:split-string (or out "") :separator '(#\Newline))))))
           (answer (and line (ignore-errors (nlk:decode-json line)))))
      (cond ((eq status :timeout)
             (fail "the browser ran past ~d seconds (the playwright section's timeout_seconds, and a margin) and was stopped"
                   (setting :timeout-seconds)))
            ((eql status 127)
             (fail "~a. Install Node.js 18 or later (https://nodejs.org), or set the playwright section's node to node's absolute path."
                   (nlk:trimmed (or err "node could not be run"))))
            ((not (hash-table-p answer))
             (fail "the Playwright driver answered nothing readable (exit ~a)~@[: ~a~]" status
                   (let ((text (nlk:trimmed (or err "")))) (and (plusp (length text)) (nlk:clip text 1500)))))
            ((gethash "ok" answer) answer)
            (t (fail "~a" (failure-words (gethash "kind" answer) (gethash "message" answer "the job failed") answer)))))))
