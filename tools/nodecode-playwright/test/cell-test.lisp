;;;; cell-test.lisp --- the playwright cell against a stubbed driver, and the real driver's own checks.
;;;;
;;;; SPDX-License-Identifier: MIT
;;;;
;;;; No test opens a browser: NODECODE-PLAYWRIGHT::*RUN* is bound to a stub
;;;; that records every argv and job and answers canned driver JSON. Under
;;;; test: the URL and allowed_hosts checks, the job each tool sends, the
;;;; output paths, eval and PDF gating, how answers and failures read. When
;;;; node is on PATH, driver.mjs itself is run for the checks it makes
;;;; before it loads Playwright.

(in-package #:nodecode.test)

(define-test-slice "playwright" "PLAYWRIGHT-CELL-" :start nodecode-playwright:start-cell)

(define-cell-lifecycle-tests "playwright"
  (:help :playwright)
  (:command "playwright")
  (:running
   (is (equal "chromium" (nodecode-playwright::setting :browser)) "chromium by default")
   (is (null (nodecode-playwright::setting :allow-eval)) "eval is off by default")
   (is (null (nodecode-playwright::setting :allowed-hosts)) "any host by default")
   (is (nle::find-tool "playwright_open") "the tools are registered")
   (is (nle::find-tool "playwright_eval") "all six"))
  (:stopped
   (is (null (nle::find-tool "playwright_open")) "and stop takes them back"))
  (:refused ("timeout_seconds" 0)
            ("max_chars" 10)
            ("browser" "opera")))

(defvar *playwright-runs* nil
  "(ARGV JOB) of every driver run the stub saw, newest first, JOB decoded.")

(defparameter +playwright-page+
  "{\"ok\":true,\"action\":\"open\",\"url\":\"https://example.com/\",\"status\":200,\"title\":\"Example\",\"ms\":321,\"playwright\":\"1.57.0\",\"console_errors\":[]}"
  "A driver answer for a page that loaded.")

(defmacro with-playwright ((&rest settings) (&optional (out '+playwright-page+) (err "") (status 0)) &body body)
  "BODY with the cell started with SETTINGS, and the driver answering OUT,
ERR and STATUS, each evaluated per run."
  `(let ((*playwright-runs* nil))
     (let ((nodecode-playwright::*run* (lambda (argv input)
                                         (push (list argv (nlk:decode-json input)) *playwright-runs*)
                                         (values ,out ,err ,status))))
       (with-cell-stop ((playwright-start ,@settings))
         ,@body))))

(defun playwright-call (name arguments)
  "NAME called the way the model calls it, as the text it reads back."
  (nle::message-content (execute-wire-call "playwright-call" name arguments)))

(defun last-job (key)
  "KEY of the newest job the stub saw, and whether the job has it."
  (gethash key (second (first *playwright-runs*))))

;;; --- URLs and hosts -------------------------------------------------------------

(deftest playwright-cell-only-http-urls ()
  (with-playwright () ()
    (dolist (url '("file:///etc/passwd" "javascript:alert(1)" "data:text/html,hi" "chrome://settings" "ftp://example.com/" "https://" "example.com"))
      (is (search "only http:// and https://" (playwright-call "playwright_open" (format nil "{\"url\": ~s}" url))) "a URL that is not http(s) is refused"))
    (is (search "space or a control character" (playwright-call "playwright_open" "{\"url\": \"https://example.com/a b\"}")) "and one with a space in it")
    (is (null *playwright-runs*) "and no browser runs for any of them")
    (playwright-call "playwright_open" "{\"url\": \"HTTPS://Example.com/x\"}")
    (is (equal "HTTPS://Example.com/x" (last-job "url")) "an https URL in any case is opened as given")))

(deftest playwright-cell-allowed-hosts ()
  (with-playwright ("allowed_hosts" (vector "app.example.com" "*.example.org")) ()
    (flet ((opened-p (url)
             (let ((before (length *playwright-runs*)))
               (playwright-call "playwright_open" (format nil "{\"url\": ~s}" url))
               (> (length *playwright-runs*) before))))
      (is (opened-p "https://app.example.com/login") "a listed host opens")
      (is (opened-p "http://App.Example.com:3000/") "in any case, on any port")
      (is (opened-p "https://a.b.example.org/") "a name under a *.domain opens")
      (is (not (opened-p "https://example.org/")) "a *.domain does not cover the domain itself")
      (is (not (opened-p "https://evil.com/")) "an unlisted host is refused")
      (is (not (opened-p "https://app.example.com.evil.com/")) "so is a listed name inside another host")
      (is (not (opened-p "https://evil.com#@app.example.com")) "or after a fragment")
      (is (not (opened-p "https://user@evil.com@app.example.com/")) "a URL carrying user@ is refused, so no host hides behind one")
      (is (not (opened-p "https://evil.com\\@app.example.com/")) "and one with a backslash, which a browser reads as a slash"))
    (is (search "not in the playwright section's allowed_hosts" (playwright-call "playwright_open" "{\"url\": \"https://evil.com/\"}")) "the refusal names the setting")
    (is (equalp #("app.example.com" "*.example.org") (last-job "allowed_hosts")) "and the driver gets the list, for redirects")))

;;; --- the job --------------------------------------------------------------------

(deftest playwright-cell-job ()
  (with-playwright ("module_path" "~/pw-project" "browser" "firefox" "timeout_seconds" 12) ()
    (playwright-call "playwright_open" "{\"url\": \"https://example.com/\", \"wait_until\": \"networkidle\"}")
    (destructuring-bind (argv job) (first *playwright-runs*)
      (is (equal '("node" "--no-warnings") (subseq argv 0 2)) "node runs the driver, warnings off")
      (is (and (uiop:string-suffix-p (third argv) "/driver.mjs") (probe-file (third argv))) "driver.mjs by its absolute path, shipped beside the cell")
      (is (= 3 (length argv)) "and nothing of the call rides argv")
      (is (equal "open" (gethash "action" job)) "the action")
      (is (equal "firefox" (gethash "browser" job)) "the section's browser")
      (is (= 12000 (gethash "timeout_ms" job)) "timeout_seconds in milliseconds")
      (is (= 1280 (gethash "width" job)) "the viewport")
      (is (equal "networkidle" (gethash "wait_until" job)) "wait_until")
      (is (not (nth-value 1 (gethash "wait_for" job))) "an unset field is left out")
      (is (equal (namestring (merge-pathnames "pw-project" (user-homedir-pathname))) (gethash "module_path" job)) "module_path with ~/ expanded"))))

(deftest playwright-cell-open-answer ()
  (with-playwright () ("{\"ok\":true,\"url\":\"https://example.com/\",\"status\":200,\"title\":\"Example\",\"ms\":321,\"playwright\":\"1.57.0\",\"console_errors\":[\"boom\",\"bang\"]}")
    (let ((answer (playwright-call "playwright_open" "{\"url\": \"https://example.com\"}")))
      (is (search "200 https://example.com/ - Example" answer) "status, final URL and title")
      (is (search "loaded in 321 ms (chromium, Playwright 1.57.0)" answer) "time, browser and version")
      (is (search (format nil "2 script errors:~%- boom~%- bang") answer) "and the script errors"))))

(deftest playwright-cell-extract ()
  (with-playwright () ("{\"ok\":true,\"url\":\"https://x.example/\",\"status\":200,\"title\":\"X\",\"total\":2,\"dropped\":0,\"items\":[{\"text\":\"Docs\",\"href\":\"https://x.example/docs\"},{\"text\":\"\",\"href\":\"https://x.example/\"}]}")
    (let ((answer (playwright-call "playwright_extract" "{\"url\": \"https://x.example/\", \"selector\": \"nav\", \"links\": true, \"attribute\": \"href\", \"max_matches\": 9999}")))
      (is (search "2 elements matched nav; their links:" answer) "what matched, and what was read")
      (is (search "[1] Docs -> https://x.example/docs" answer) "one numbered link per line")
      (is (search "[2] (no text) -> https://x.example/" answer) "a link with no text says so")
      (is (eq t (last-job "links")) "the job asks for links")
      (is (not (nth-value 1 (gethash "attribute" (second (first *playwright-runs*))))) "links win over attribute")
      (is (= 500 (last-job "max_matches")) "max_matches is held to 500"))
    (playwright-call "playwright_extract" "{\"url\": \"https://x.example/\", \"max_matches\": 0}")
    (is (= 1 (last-job "max_matches")) "and to at least 1")
    (is (equal "body" (last-job "selector")) "the selector defaults to body")))

(deftest playwright-cell-snapshot ()
  (with-playwright () ("{\"ok\":true,\"url\":\"https://x.example/\",\"status\":200,\"title\":\"X\",\"format\":\"aria\",\"text\":\"- heading \\\"Hi\\\" [level=1]\",\"clipped\":50000}")
    (let ((answer (playwright-call "playwright_snapshot" "{\"url\": \"https://x.example/\"}")))
      (is (search (format nil "accessibility tree:~%- heading \"Hi\" [level=1]") answer) "the tree under its heading")
      (is (search "[clipped at 30000 of 50000 characters]" answer) "and a clip said"))))

;;; --- files ------------------------------------------------------------------------

(deftest playwright-cell-output-paths ()
  (with-playwright () ("{\"ok\":true,\"url\":\"https://x.example/\",\"status\":200,\"title\":\"X\",\"bytes\":1234}")
    (is (search "path must be absolute" (playwright-call "playwright_screenshot" "{\"url\": \"https://x.example/\", \"path\": \"shot.png\"}")) "a relative path is refused")
    (is (search "path must end in .png or .jpg or .jpeg" (playwright-call "playwright_screenshot" "{\"url\": \"https://x.example/\", \"path\": \"/tmp/shot.gif\"}")) "so is another kind of file")
    (is (search "does not exist" (playwright-call "playwright_screenshot" "{\"url\": \"https://x.example/\", \"path\": \"/no-such-folder-here/shot.png\"}")) "and a folder that is not there")
    (is (null *playwright-runs*) "none of them runs a browser")
    (let ((answer (playwright-call "playwright_screenshot" "{\"url\": \"https://x.example/\", \"full_page\": true}")))
      (is (search "/nodecode-playwright/screenshot-" (last-job "path")) "no path writes under the temp folder")
      (is (uiop:string-suffix-p (last-job "path") ".png") "as a PNG")
      (is (eq t (last-job "full_page")) "full_page rides the job")
      (is (search "(1,234 bytes)" answer) "and the answer says where and how big"))
    (let ((path (namestring (merge-pathnames "page.pdf" (uiop:temporary-directory)))))
      (playwright-call "playwright_pdf" (format nil "{\"url\": \"https://x.example/\", \"path\": ~s, \"paper\": \"Letter\", \"landscape\": true}" path))
      (is (equal path (last-job "path")) "a PDF goes where it is told")
      (is (equal "Letter" (last-job "format")) "on the paper asked for")
      (is (eq t (last-job "landscape")) "landscape"))))

(deftest playwright-cell-pdf-needs-chromium ()
  (with-playwright ("browser" "webkit") ()
    (is (search "only chromium prints to PDF" (playwright-call "playwright_pdf" "{\"url\": \"https://x.example/\"}")) "another browser is refused")
    (is (null *playwright-runs*) "before a browser runs")))

;;; --- eval -------------------------------------------------------------------------

(deftest playwright-cell-eval-is-opt-in ()
  (with-playwright () ()
    (is (search "allow_eval" (playwright-call "playwright_eval" "{\"url\": \"https://x.example/\", \"script\": \"1+1\"}")) "off by default, and says how to turn it on")
    (is (null *playwright-runs*) "before a browser runs"))
  (with-playwright ("allow_eval" t) ("{\"ok\":true,\"url\":\"https://x.example/\",\"status\":200,\"title\":\"X\",\"text\":\"42\"}")
    (let ((answer (playwright-call "playwright_eval" "{\"url\": \"https://x.example/\", \"script\": \"document.links.length\"}")))
      (is (equal "document.links.length" (last-job "script")) "the script rides the job, not argv")
      (is (search "=> 42" answer) "and its value comes back"))
    (is (search "script is empty" (playwright-call "playwright_eval" "{\"url\": \"https://x.example/\", \"script\": \"  \"}")) "a blank script is refused")))

;;; --- failures -----------------------------------------------------------------------

(deftest playwright-cell-failures-say-what-to-do ()
  (flet ((open-with (out err status)
           (let ((*playwright-runs* nil))
             (let ((nodecode-playwright::*run* (lambda (argv input) (declare (ignore argv input)) (values out err status))))
               (with-cell-stop ((playwright-start))
                 (playwright-call "playwright_open" "{\"url\": \"https://x.example/\"}"))))))
    (let ((answer (open-with "{\"ok\":false,\"kind\":\"missing-module\",\"message\":\"x\",\"searched\":[\"/srv/app\"]}" "" 2)))
      (is (search "npm install -g playwright" answer) "no Playwright: how to install it")
      (is (search "module_path" answer) "or where to point the cell")
      (is (search "/srv/app" answer) "and where it looked"))
    (is (search "npx playwright install chromium" (open-with "{\"ok\":false,\"kind\":\"missing-browser\",\"message\":\"Playwright 1.57.0 has no chromium downloaded\"}" "" 2)) "no browser: how to download it")
    (is (search "Install Node.js 18 or later" (open-with nil "node could not be run: not found" 127)) "no node: how to get it")
    (is (search "ran past 30 seconds" (open-with "" "" :timeout)) "a run that hangs is stopped and said")
    (let ((answer (open-with "Segmentation fault" "oops at line 3" 139)))
      (is (search "answered nothing readable (exit 139)" answer) "output that is not the driver's JSON")
      (is (search "oops at line 3" answer) "shows the driver's stderr"))
    (is (search "net::ERR_NAME_NOT_RESOLVED" (open-with "{\"ok\":false,\"kind\":\"navigation\",\"message\":\"page.goto: net::ERR_NAME_NOT_RESOLVED at https://x.example/\"}" "" 2)) "a page that does not load says why")))

(deftest playwright-cell-check-command ()
  (with-playwright () ("{\"ok\":true,\"action\":\"check\",\"node\":\"v24.1.0\",\"playwright\":\"1.57.0\",\"browser\":\"chromium\",\"browser_ready\":false}")
    (let ((answer (nodecode-playwright::run-command "" nil)))
      (is (search "node v24.1.0, Playwright 1.57.0, chromium not downloaded: run `npx playwright install chromium`" answer) "/playwright says what is missing")
      (is (search "any http(s) host; playwright_eval off" answer) "and the gates")
      (is (equal "check" (last-job "action")) "through the driver's check"))))

;;; --- the real driver ----------------------------------------------------------------

(defun driver-answer (input)
  "driver.mjs run by the real node over INPUT => its decoded answer, or NIL
when node is not on PATH."
  (let ((out (ignore-errors (nlk:run-bounded (list "node" "--no-warnings" (nodecode-playwright::driver-path))
                                             :seconds 60 :input input))))
    (and out (ignore-errors (nlk:decode-json (nlk:trimmed out))))))

(deftest playwright-cell-real-driver-refuses-first ()
  (when (ignore-errors (nlk:run-bounded '("node" "--version") :seconds 30))
    (let ((answer (driver-answer "{\"action\":\"open\",\"url\":\"file:///etc/passwd\"}")))
      (is (equal "refused" (gethash "kind" answer)) "the driver refuses a file: URL itself"))
    (let ((answer (driver-answer "{\"action\":\"open\",\"url\":\"https://example.org/\",\"allowed_hosts\":[\"*.example.org\"]}")))
      (is (search "allowed_hosts" (gethash "message" answer "")) "and a host allowed_hosts does not cover, by the same rule"))
    (let ((answer (driver-answer "not json")))
      (is (equal "job" (gethash "kind" answer)) "and a job that is not JSON"))))

;;; --- review regressions --------------------------------------------------------

(deftest playwright-cell-ipv6-hosts ()
  (dolist (rule '("::1" "[::1]"))
    (with-playwright ("allowed_hosts" (vector rule)) ()
      (playwright-call "playwright_open" "{\"url\": \"http://[::1]:8080/\"}")
      (is (= 1 (length *playwright-runs*)) "an IPv6 host is let in, the rule written with or without brackets"))))

(deftest playwright-cell-a-folder-is-no-file ()
  (with-playwright () ()
    (let ((folder (namestring (merge-pathnames "nodecode-playwright-test.png/" (uiop:temporary-directory)))))
      (ensure-directories-exist folder)
      (unwind-protect
           (is (search "is a folder" (playwright-call "playwright_screenshot" (format nil "{\"url\": \"https://x.example/\", \"path\": ~s}" (string-right-trim "/" folder)))) "a path that is a folder is refused")
        (uiop:delete-empty-directory folder))
      (is (null *playwright-runs*) "before a browser runs"))))

(deftest playwright-cell-real-driver-reads-urls-safely ()
  (when (ignore-errors (nlk:run-bounded '("node" "--version") :seconds 30))
    (let ((answer (driver-answer "{\"action\":\"open\",\"url\":\"http://[bad\"}")))
      (is (equal "refused" (gethash "kind" answer)) "a malformed URL is refused, not thrown"))
    (let ((answer (driver-answer "{\"action\":\"open\",\"url\":\"http://[bad\",\"allowed_hosts\":[\"x.example\"]}")))
      (is (equal "refused" (gethash "kind" answer)) "with allowed_hosts too"))
    (dolist (rule '("::1" "[::1]"))
      (let ((answer (driver-answer (format nil "{\"action\":\"open\",\"url\":\"http://[::1]:8080/\",\"allowed_hosts\":[~s],\"module_path\":\"/nonexistent-nodecode-test\"}" rule))))
        (is (not (equal "refused" (gethash "kind" answer))) "the driver lets an IPv6 host in too, either way it is written")))
    (let ((answer (driver-answer "{\"action\":\"open\",\"url\":\"file://x.example/etc/passwd\",\"allowed_hosts\":[\"x.example\"]}")))
      (is (equal "refused" (gethash "kind" answer)) "a file: URL on an allowed host is still refused"))))
