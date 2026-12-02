;;;; cell.lisp --- the primer, the section, the /playwright command, the declaration.
;;;;
;;;; SPDX-License-Identifier: MIT
;;;;
;;;; Config, a sibling top-level key:
;;;;   "playwright": {"node": "node", "module_path": "", "browser": "chromium",
;;;;                  "timeout_seconds": 30, "max_chars": 30000,
;;;;                  "viewport_width": 1280, "viewport_height": 800,
;;;;                  "allowed_hosts": [], "allow_eval": false}
;;;; A vetoed section ("enabled": false) installs nothing.

(in-package #:nodecode-playwright)

(defparameter +primer+
  "A headless browser is available through the nodecode-playwright cell (Playwright). Every
call opens a fresh browser with no cookies or login, runs the page's JavaScript, and closes.
  playwright_open        whether a URL loads: status, final URL, title, time, script errors.
  playwright_snapshot    the page as an accessibility tree: headings, links, buttons, fields.
  playwright_extract     the text, an attribute, or the links of what a CSS selector matches.
  playwright_screenshot  a PNG or JPEG of the page or one element, written to a file.
  playwright_pdf         the page printed to a PDF file (chromium only).
  playwright_eval        a JavaScript expression's value in the page (only with allow_eval).
How to work: playwright_snapshot first to see what is on the page, then playwright_extract
with a selector for exactly what you need. wait_for a selector when content renders late.
Only http:// and https:// URLs open, and only the hosts in allowed_hosts when the operator
set that list. The operator checks node, Playwright and the browser with /playwright."
  "What (help :playwright) answers while the cell runs.")

(defun run-command (args session-id)
  "One /playwright invocation: node, Playwright and the browser, checked."
  (declare (ignore session-id))
  (if (string= "" (nlk:trimmed (or args "")))
      (handler-case
          (let ((answer (drive "check")))
            (format nil "node ~a, Playwright ~a, ~a ~:[not downloaded: run `npx playwright install ~a`~;ready~*~]; ~:[any http(s) host~;~:*allowed hosts ~{~a~^, ~}~]; playwright_eval ~:[off~;on~]"
                    (gethash "node" answer) (gethash "playwright" answer) (setting :browser)
                    (gethash "browser_ready" answer) (setting :browser)
                    (setting :allowed-hosts) (setting :allow-eval)))
        (playwright-error (condition) (playwright-error-detail condition)))
      (format nil "/playwright takes nothing, and checks node, Playwright and the browser; it read ~s" args)))

(nle:define-cell playwright
  (:section ("playwright")
    (:guide "install Node.js 18 or later and Playwright (`npm install -g playwright`, then `npx playwright install chromium`); next step: /playwright checks them")
    ("node" :string :default "node"
     :doc "the node binary: a name on PATH or an absolute path")
    ("module_path" :string :default ""
     :doc "the folder Playwright is installed in (a project folder, or npm's global node_modules); empty looks in NODE_PATH, the working folder and npm root -g")
    ("browser" :choice :options '("chromium" "firefox" "webkit") :default "chromium"
     :doc "the browser every call opens")
    ("timeout_seconds" :integer :default 30 :min 1
     :doc "how long one step (opening, waiting, reading) may take")
    ("max_chars" :integer :default 30000 :min 1000
     :doc "how many characters of page text one answer carries")
    ("viewport_width" :integer :default 1280 :min 200
     :doc "the browser window's width in CSS pixels")
    ("viewport_height" :integer :default 800 :min 200
     :doc "the browser window's height in CSS pixels")
    ("allowed_hosts" :list :default '()
     :doc "the only hosts (app.example.com) and *.domains a page or its iframes may open or move to; empty lets in any http(s) host")
    ("allow_eval" :boolean :default nil
     :doc "let playwright_eval run the model's JavaScript in pages"))
  (:help :playwright
         "playwright: open, read, screenshot and print web pages in a headless browser - (help :playwright)"
         +primer+)
  (:tool "playwright_open" (nlk:contract 'open-page) #'open-page)
  (:tool "playwright_snapshot" (nlk:contract 'snapshot) #'snapshot)
  (:tool "playwright_extract" (nlk:contract 'extract) #'extract)
  (:tool "playwright_screenshot" (nlk:contract 'screenshot) #'screenshot)
  (:tool "playwright_pdf" (nlk:contract 'pdf) #'pdf)
  (:tool "playwright_eval" (nlk:contract 'evaluate) #'evaluate)
  (:command "playwright" 'run-command
            :description "Playwright: check node, Playwright and the browser"
            :session nil))
