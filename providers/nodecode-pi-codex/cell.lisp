;;;; SPDX-License-Identifier: MIT
(defpackage #:nodecode-pi-codex (:use #:cl))
(in-package #:nodecode-pi-codex)
(nlk:define-peripheral pi-codex :not-running t)

(defparameter +provider+ "pi-codex")
(defparameter +endpoint+ "https://chatgpt.com/backend-api/codex/responses")

(defun selected-p (key)
  (and (stringp key)
       (or (equal key "openai-codex")
           (and (uiop:string-prefix-p "openai-codex-" key)
                (> (length key) 13)
                (char/= #\0 (char key 13))
                (every (lambda (c) (char<= #\0 c #\9)) (subseq key 13))))))

(defun header-p (value)
  (and (stringp value) (plusp (length value))
       (every (lambda (c) (< 32 (char-code c) 127)) value)))

(defun read-login (path key)
  ;; Never echo a parser error: the input may contain other accounts.
  (ignore-errors
    (let* ((store (nlk:decode-json (uiop:read-file-string path)))
           (entry (nlk:json-value store :object key))
           (access (nlk:json-value entry :text "access"))
           (id (nlk:json-value entry :text "accountId"))
           (expiry (nlk:json-value entry :number "expires")))
      (when (and (equal "oauth" (nlk:json-value entry :text "type"))
                 (header-p access) (header-p id) (integerp expiry)
                 (> expiry (* 1000 (- (get-universal-time) 2208988800)))
                 (equal id (or (nodecode-openai-codex::token-profile access) id)))
        (nle:make-credential access :oauth
                             (list :headers `(("chatgpt-account-id" . ,id))
                                   :endpoint +endpoint+ :cache-key (format nil "pi-codex:~a:~a" key id)))))))

(defun resolve-login (key endpoint path)
  (or (and (selected-p key) (or (null endpoint) (equal endpoint +endpoint+))
           (read-login path key))
      (if endpoint
          (error 'nle:credential-error :detail "pi-codex: check the endpoint and selected account; renew the login in Pi")
          (nle:make-credential "public" :public))))

(defun credential (op next)
  (if (equal +provider+ (getf op :provider))
      (resolve-login (setting :account) (getf op :endpoint)
                     (merge-pathnames ".pi/agent/auth.json" (user-homedir-pathname)))
      (funcall next op)))

(defun catalog (next &optional (key (setting :account)))
  (let ((base (funcall next)))
    (if (and (selected-p key) (nle::find-lane-by-name "openai-codex" nil))
        (let ((result (if base (alexandria:copy-hash-table base) (make-hash-table :test 'equal)))
              (row (nodecode-openai-codex::catalog-row nil +provider+)))
          (setf (gethash "name" row) "Pi (Codex)"
                (gethash "api" row) "https://chatgpt.com/backend-api/codex"
                (gethash "env" row) #()
                (gethash +provider+ result) row)
          result)
        base)))

(nle:define-cell pi-codex
  (:section ("pi-codex")
    ("account" :string :default "" :doc "Exact Pi key: openai-codex or openai-codex-N"))
  (:hook 'nle::models-catalog-table #'catalog)
  (:hook :credential #'credential))
