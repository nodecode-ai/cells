;;;; cell-test.lisp --- the tinypng cell against a stubbed Tinify API.
;;;;
;;;; SPDX-License-Identifier: MIT
;;;;
;;;; No test touches the network: NLK:HTTP is stubbed to answer by method and
;;;; URL, and records every request. Under test: what each call sends, that
;;;; the key rides its header only and goes to no other host, that nothing but
;;;; an image is ever sent, where results land, that an original survives
;;;; unless overwrite says otherwise, and how each refusal reads.

(in-package #:nodecode.test)

(define-test-slice "tinypng" "TINYPNG-CELL-" :start nodecode-tinypng:start-cell)

(define-cell-lifecycle-tests "tinypng"
  (:help :tinypng)
  (:command "tinypng")
  (:running
   (is (equal "https://api.tinify.com" (nodecode-tinypng::setting :base-url)) "Tinify's API by default")
   (is (nle::find-tool "tinypng_compress") "the tool is registered"))
  (:stopped
   (is (null (nle::find-tool "tinypng_compress")) "and stop takes it back"))
  (:refused ("timeout" 0)
            ("max_images" 0)
            ("max_mb" 0)))

(defparameter +tinypng-key+ "fakekeyfortests"
  "The key the tests start the cell with.")

(defparameter +tinypng-result+ "https://api.tinify.com/output/r1"
  "Where the stub says a result waits.")

(defvar *tinypng-requests* nil
  "(METHOD URL HEADERS CONTENT) of every request the stub saw, newest first.")

(defun tinypng-octets (&rest bytes)
  "BYTES as an octet vector."
  (coerce bytes '(vector (unsigned-byte 8))))

(defun tinypng-image (type size)
  "SIZE octets that open the way an image of TYPE does."
  (let ((octets (make-array size :element-type '(unsigned-byte 8) :initial-element 7)))
    (replace octets (ecase type
                      (:png (tinypng-octets #x89 #x50 #x4E #x47 #x0D #x0A #x1A #x0A))
                      (:jpeg (tinypng-octets #xFF #xD8 #xFF #xE0))
                      (:webp (tinypng-octets #x52 #x49 #x46 #x46 1 2 3 4 #x57 #x45 #x42 #x50))
                      (:heic (tinypng-octets 0 0 0 #x18 #x66 #x74 #x79 #x70 #x68 #x65 #x69 #x63))))
    octets))

(defun tinypng-headers (&rest pairs)
  "PAIRS as the header table an answer carries."
  (let ((table (make-hash-table :test #'equal)))
    (loop for (name value) on pairs by #'cddr do (setf (gethash name table) value))
    table))

(defun tinypng-accepted (size &key (count "3") (location +tinypng-result+))
  "The answer to an upload that came out as SIZE bytes."
  (values (sb-ext:string-to-octets (format nil "{\"output\":{\"size\":~d}}" size)) 201
          (tinypng-headers "location" location "compression-count" count)))

(defun tinypng-result (type size &key (count "3"))
  "The answer that carries the image itself."
  (values (tinypng-image type size) 200
          (tinypng-headers "content-type" (format nil "image/~(~a~)" type) "image-width" "530" "image-height" "300"
                           "compression-count" count)))

(defun tinypng-trouble (status code message)
  "A refusal the way Tinify words one."
  (values (sb-ext:string-to-octets (format nil "{\"error\":\"~a\",\"message\":\"~a\"}" code message)) status
          (tinypng-headers "compression-count" "3")))

(defmacro with-tinypng ((dir &key (start `(tinypng-start "api_key" +tinypng-key+))) routes &body body)
  "BODY with DIR a fresh folder, the cell started by START, and NLK:HTTP
answering by method and URL: ROUTES are (METHOD FRAGMENT FORM), in order."
  `(let ((*tinypng-requests* nil))
     (with-temp-directory (,dir "tinypng")
       (with-stubbed-fdefinition (nlk:http (method url &rest options)
                                   (push (list method url (getf options :headers) (getf options :content))
                                         *tinypng-requests*)
                                   (cond ,@(loop for (verb fragment form) in routes
                                                 collect `((and (eq ,verb method) (search ,fragment url)) ,form))
                                         (t (tinypng-trouble 500 "Unexpected" "no route"))))
         (with-cell-stop (,start)
           ,@body)))))

(defun tinypng-put (dir name octets)
  "OCTETS written to NAME in DIR => its native name."
  (let ((path (concatenate 'string (uiop:native-namestring dir) name)))
    (nlk:write-file-atomically path octets)
    path))

(defun tinypng-bytes (path)
  "The octets PATH holds, or NIL when it does not exist."
  (with-open-file (in (sb-ext:parse-native-namestring path) :element-type '(unsigned-byte 8) :if-does-not-exist nil)
    (when in
      (let ((octets (make-array (file-length in) :element-type '(unsigned-byte 8))))
        (read-sequence octets in)
        octets))))

(defun tinypng-call (paths &rest members)
  "tinypng_compress on PATHS with MEMBERS (name json-text ...), as the text the model reads."
  (nle::message-content
   (execute-wire-call "tinypng-call" "tinypng_compress"
                      (format nil "{\"paths\": [~{~a~^, ~}]~{, ~s: ~a~}}" (mapcar #'nlk::json-string-literal paths) members))))

(defun tinypng-sent (index)
  "The body of request INDEX, oldest first, as text."
  (let ((content (fourth (nth index (reverse *tinypng-requests*)))))
    (if (stringp content) content (map 'string #'code-char content))))

;;; --- one image -----------------------------------------------------------------

(deftest tinypng-cell-compresses-beside-the-original ()
  (with-tinypng (dir) ((:post "/shrink" (tinypng-accepted 400)) (:get "/output/r1" (tinypng-result :png 400)))
    (let* ((path (tinypng-put dir "hero.png" (tinypng-image :png 1000)))
           (answer (tinypng-call (list path)))
           (upload (second *tinypng-requests*)))
      (is (equal "https://api.tinify.com/shrink" (second upload)) "POST /shrink")
      (is (equalp (tinypng-image :png 1000) (fourth upload)) "with the file's own bytes")
      (is (equal "Basic YXBpOmZha2VrZXlmb3J0ZXN0cw==" (cdr (assoc "Authorization" (third upload) :test #'equal))) "the key as the password of api")
      ;; Tinify answers 415 to a download without a type, and the HTTP client
      ;; keeps the type only of a request that has content.
      (is (equal "application/json" (cdr (assoc "Content-Type" (third (first *tinypng-requests*)) :test #'equal))) "the download says a type")
      (is (equalp #() (fourth (first *tinypng-requests*))) "beside an empty body")
      (is (search "1.0 KB -> 400 B (-60%), 530x300, saved as hero.min.png" answer) "the answer says what it did")
      (is (search "compressions this month: 3" answer) "and the month's count")
      (is (null (search +tinypng-key+ answer)) "and never the key")
      (is (= 1000 (length (tinypng-bytes path))) "the original is untouched")
      (is (= 400 (length (tinypng-bytes (concatenate 'string (uiop:native-namestring dir) "hero.min.png")))) "the result is beside it"))))

(deftest tinypng-cell-overwrite-replaces-the-original ()
  (with-tinypng (dir) ((:post "/shrink" (tinypng-accepted 400)) (:get "/output/r1" (tinypng-result :png 400)))
    (let* ((path (tinypng-put dir "hero[1].png" (tinypng-image :png 1000)))
           (answer (tinypng-call (list path) "overwrite" "true")))
      (is (search "saved as the same file" answer) "said")
      (is (= 400 (length (tinypng-bytes path))) "and done, whatever characters the name holds"))))

(deftest tinypng-cell-an-image-already-small-is-left-alone ()
  (with-tinypng (dir) ((:post "/shrink" (tinypng-accepted 1000)))
    (let* ((path (tinypng-put dir "hero.png" (tinypng-image :png 1000)))
           (answer (tinypng-call (list path) "overwrite" "true")))
      (is (search "already as small as TinyPNG makes it" answer) "said")
      (is (= 1 (length *tinypng-requests*)) "nothing is fetched")
      (is (= 1000 (length (tinypng-bytes path))) "and nothing written"))))

(deftest tinypng-cell-converts-and-resizes-in-one-request ()
  (with-tinypng (dir) ((:post "/shrink" (tinypng-accepted 400)) (:post "/output/r1" (tinypng-result :webp 200 :count "5")))
    (let* ((path (tinypng-put dir "hero.png" (tinypng-image :png 1000)))
           (answer (tinypng-call (list path) "convert" "\"webp\"" "resize" "\"fit\"" "width" "530" "height" "300"
                                 "preserve" "[\"copyright\"]"))
           (request (nlk:decode-json (tinypng-sent 1))))
      (is (equal "image/webp" (gethash "type" (gethash "convert" request))) "the type")
      (is (equal "fit" (gethash "method" (gethash "resize" request))) "the way to resize")
      (is (= 530 (gethash "width" (gethash "resize" request))) "the width")
      (is (equalp #("copyright") (coerce (gethash "preserve" request) 'vector)) "the metadata to keep")
      (is (search "saved as hero.webp" answer) "under its own extension")
      (is (search "compressions this month: 5" answer) "the count is the last one said"))))

(deftest tinypng-cell-heic-comes-out-as-jpeg ()
  (with-tinypng (dir) ((:post "/shrink" (tinypng-accepted 400)) (:get "/output/r1" (tinypng-result :jpeg 400)))
    (let ((path (tinypng-put dir "photo.heic" (tinypng-image :heic 1000))))
      (is (search "saved as photo.jpg" (tinypng-call (list path) "overwrite" "true")) "beside the original even with overwrite")
      (is (= 1000 (length (tinypng-bytes path))) "which stays"))))

;;; --- what is never sent ----------------------------------------------------------

(deftest tinypng-cell-only-images-leave-the-machine ()
  (with-tinypng (dir) ()
    (let ((path (tinypng-put dir "secrets.png" "API_KEY=hunter2 and more than twelve characters")))
      (is (search "so it was not sent" (tinypng-call (list path))) "a file that only calls itself an image is refused")
      (is (search "there is no such file" (tinypng-call (list (concatenate 'string path ".gone")))) "a missing one too")
      (is (search "it is a folder" (tinypng-call (list (uiop:native-namestring dir)))) "and a folder")
      (is (null *tinypng-requests*) "before any request"))))

(deftest tinypng-cell-a-file-in-the-way-is-refused-first ()
  (with-tinypng (dir) ()
    (let ((path (tinypng-put dir "hero.png" (tinypng-image :png 1000))))
      (tinypng-put dir "hero.min.png" (tinypng-image :png 50))
      (is (search "hero.min.png is there already: say overwrite" (tinypng-call (list path))) "said")
      (is (null *tinypng-requests*) "before a compression is spent"))))

(deftest tinypng-cell-a-file-over-max-mb-is-refused ()
  (with-tinypng (dir :start (tinypng-start "api_key" +tinypng-key+ "max_mb" 1)) ()
    (let ((path (tinypng-put dir "big.png" (tinypng-image :png 1100000))))
      (is (search "over the tinypng section's max_mb (1)" (tinypng-call (list path))) "said")
      (is (null *tinypng-requests*) "before any request"))))

(deftest tinypng-cell-impossible-asks-are-refused-first ()
  (with-tinypng (dir) ()
    (let ((path (tinypng-put dir "hero.png" (tinypng-image :png 1000))))
      (flet ((says (text &rest members)
               (is (search text (apply #'tinypng-call (list path) members)) text)))
        (says "need resize" "width" "100")
        (says "a width or a height, not both" "resize" "\"scale\"" "width" "100" "height" "100")
        (says "takes both a width and a height" "resize" "\"cover\"" "width" "100")
        (says "1 to 150000 pixels" "resize" "\"scale\"" "width" "0")
        (says "six-digit hex colour" "background" "\"#abc\"")
        (says "copyright, creation and location" "preserve" "[\"camera\"]"))
      (is (null *tinypng-requests*) "before any request"))))

;;; --- the key ---------------------------------------------------------------------

(deftest tinypng-cell-no-key-is-said-with-where-it-goes ()
  (with-tinypng (dir :start (tinypng-start "api_key_env" "NODECODE_TEST_NO_SUCH_KEY")) ()
    (let ((path (tinypng-put dir "hero.png" (tinypng-image :png 1000))))
      (is (search "https://tinypng.com/developers" (tinypng-call (list path))) "where to get one")
      (is (null *tinypng-requests*) "before any request"))))

(deftest tinypng-cell-the-key-goes-to-no-other-host ()
  (with-tinypng (dir) ((:post "/shrink" (tinypng-accepted 400 :location "https://elsewhere.example/output/r1")))
    (let ((path (tinypng-put dir "hero.png" (tinypng-image :png 1000))))
      (is (search "names no result under https://api.tinify.com/output/" (tinypng-call (list path))) "another address is refused")
      (is (= 1 (length *tinypng-requests*)) "and never asked")))
  (dolist (url '("http://api.tinify.com" "https://api.tinify.com@elsewhere.example" "ftp://api.tinify.com"))
    (with-tinypng (dir :start (tinypng-start "api_key" +tinypng-key+ "base_url" url)) ()
      (let ((path (tinypng-put dir "hero.png" (tinypng-image :png 1000))))
        (is (search "base_url" (tinypng-call (list path))) url)
        (is (null *tinypng-requests*) "before any request")))))

;;; --- several images, and trouble ----------------------------------------------------

(deftest tinypng-cell-one-images-trouble-is-its-own ()
  (with-tinypng (dir) ((:post "/shrink" (tinypng-accepted 400)) (:get "/output/r1" (tinypng-result :png 400)))
    (let ((answer (tinypng-call (list (tinypng-put dir "a.png" (tinypng-image :png 1000))
                                      (tinypng-put dir "notes.txt" "nothing to see in this file")
                                      (tinypng-put dir "b.png" (tinypng-image :png 3000))))))
      (is (search "saved as a.min.png" answer) "the first is done")
      (is (search "notes.txt: it is not a PNG" answer) "the second is refused")
      (is (search "saved as b.min.png" answer) "the third is done all the same")
      (is (search "2 images: 4.0 KB -> 800 B (-80%)" answer) "and the total counts what was written"))))

(deftest tinypng-cell-a-reached-limit-stops-the-rest ()
  (with-tinypng (dir) ((:post "/shrink" (tinypng-trouble 429 "TooManyRequests" "Your monthly limit has been exceeded")))
    (let ((answer (tinypng-call (list (tinypng-put dir "a.png" (tinypng-image :png 1000))
                                      (tinypng-put dir "b.png" (tinypng-image :png 1000))))))
      (is (search "Your monthly limit has been exceeded" answer) "in Tinify's words")
      (is (search "not sent: " answer) "the rest is named")
      (is (= 1 (length *tinypng-requests*)) "and not tried"))))

(deftest tinypng-cell-two-results-never-share-a-name ()
  (with-tinypng (dir) ((:post "/shrink" (tinypng-accepted 400)) (:post "/output/r1" (tinypng-result :webp 200)))
    (let ((answer (tinypng-call (list (tinypng-put dir "hero.png" (tinypng-image :png 1000))
                                      (tinypng-put dir "hero.jpg" (tinypng-image :jpeg 1000)))
                                "convert" "\"webp\"" "overwrite" "true")))
      (is (search "hero.webp was written from another image of this call" answer) "even with overwrite")
      (is (= 2 (length *tinypng-requests*)) "and no compression is spent on it"))))

(deftest tinypng-cell-an-answer-of-another-kind-is-not-written ()
  (with-tinypng (dir) ((:post "/shrink" (tinypng-accepted 400))
                       (:get "/output/r1" (values (sb-ext:string-to-octets "<html>") 200 (tinypng-headers "content-type" "text/html"))))
    (let ((path (tinypng-put dir "hero.png" (tinypng-image :png 1000))))
      (is (search "nothing was written" (tinypng-call (list path) "overwrite" "true")) "said")
      (is (= 1000 (length (tinypng-bytes path))) "the original stands"))))

;;; --- /tinypng ------------------------------------------------------------------------

(deftest tinypng-cell-the-command-checks-the-key ()
  (with-tinypng (dir) ((:post "/shrink" (tinypng-trouble 400 "InputMissing" "Input file is empty")))
    (is (equal "TinyPNG accepted the key: 3 compressions this month" (nodecode-tinypng::run-command "" nil)) "the count, with nothing compressed")
    (is (null (fourth (first *tinypng-requests*))) "nothing was sent"))
  (with-tinypng (dir) ((:post "/shrink" (tinypng-trouble 401 "Unauthorized" "Credentials are invalid.")))
    (is (search "refused the API key (HTTP 401): Credentials are invalid" (nodecode-tinypng::run-command "" nil)) "a refused key is said")))
