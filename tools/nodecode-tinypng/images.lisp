;;;; images.lisp --- which files are sent, where each result goes, and the tool.
;;;;
;;;; SPDX-License-Identifier: MIT
;;;;
;;;; A file is sent to Tinify only when its own first bytes say it is an image
;;;; the API takes: never by its name, so no other file can leave the machine
;;;; through here. Where the result goes is settled, and refused when
;;;; something is there already, before the file is sent. A result that is not
;;;; smaller is not written.

(in-package #:nodecode-tinypng)

(defparameter +types+
  '(("png" "image/png" "png")
    ("jpeg" "image/jpeg" "jpg" "jpeg" "jpe" "jfif")
    ("webp" "image/webp" "webp")
    ("avif" "image/avif" "avif")
    ("jxl" "image/jxl" "jxl"))
  "The types Tinify writes: the word the tool takes, the media type, then the
file extensions, the one a new file gets first.")

(defun image-type (octets)
  "The word for what OCTETS are by their first bytes: a +TYPES+ word, heic
(which Tinify reads and answers as JPEG), or NIL for anything else."
  (flet ((bytes (at &rest wanted)
           (and (>= (length octets) (+ at (length wanted)))
                (loop for byte in wanted
                      for i from at
                      always (eql byte (aref octets i)))))
         (brand (&rest names)
           (and (>= (length octets) 12)
                (member (map 'string #'code-char (subseq octets 8 12)) names :test #'string=))))
    (cond ((bytes 0 #x89 #x50 #x4E #x47 #x0D #x0A #x1A #x0A) "png")
          ((bytes 0 #xFF #xD8 #xFF) "jpeg")
          ((and (bytes 0 #x52 #x49 #x46 #x46) (brand "WEBP")) "webp")
          ((or (bytes 0 #xFF #x0A) (bytes 0 0 0 0 #x0C #x4A #x58 #x4C #x20)) "jxl")
          ((bytes 4 #x66 #x74 #x79 #x70)
           (cond ((brand "avif" "avis") "avif")
                 ((brand "heic" "heix" "hevc" "hevx" "heim" "heis" "mif1" "msf1") "heic"))))))

(defun file-octets (path)
  "PATH's bytes, refused past the section's max_mb."
  (with-open-file (in (sb-ext:parse-native-namestring path) :element-type '(unsigned-byte 8))
    (let ((size (file-length in)))
      (when (> size (* 1000000 (setting :max-mb)))
        (fail "it is ~,1f MB, over the tinypng section's max_mb (~d)" (/ size 1000000) (setting :max-mb)))
      (let ((octets (make-array size :element-type '(unsigned-byte 8))))
        (read-sequence octets in)
        octets))))

(defun source-file (path)
  "PATH as the model wrote it, relative to the session's folder => the file's
own native name, every link in it resolved."
  (unless (and (stringp path) (plusp (length (nlk:trimmed path))))
    (fail "a path is a string naming an image file, not ~s" path))
  (let ((file (probe-file (nle::eval-snippet-path path))))
    (cond ((null file) (fail "there is no such file"))
          ((uiop:directory-pathname-p file) (fail "it is a folder: name the image files in it"))
          (t (uiop:native-namestring file)))))

(defun split-name (native)
  "(values STEM EXTENSION) of the file name NATIVE, the folder on STEM and the
extension without its dot, NIL when there is none."
  (let* ((slash (position-if (lambda (c) (find c "/\\")) native :from-end t))
         (dot (position #\. native :from-end t)))
    (if (and dot (> dot (if slash (1+ slash) 0)))
        (values (subseq native 0 dot) (subseq native (1+ dot)))
        (values native nil))))

(defvar *targets* '()
  "Where the results of the call under way went, so two images never share one.")

(defun target-file (source type wanted overwrite)
  "Where the result of SOURCE, an image of TYPE, goes when it comes out as
WANTED. Another type goes beside it under its own extension. The same type
goes over SOURCE with OVERWRITE, and beside it as NAME.min.EXT without. A
file already there is refused unless OVERWRITE."
  (multiple-value-bind (stem extension) (split-name source)
    (let* ((extensions (cddr (assoc wanted +types+ :test #'string=)))
           (target (cond ((not (string= type wanted)) (format nil "~a.~a" stem (first extensions)))
                         (overwrite source)
                         (t (format nil "~a.min.~a" stem (or extension (first extensions)))))))
      (when (member target *targets* :test #'string=)
        (fail "~a was written from another image of this call" (file-namestring (uiop:parse-native-namestring target))))
      (when (and (not overwrite) (probe-file (uiop:parse-native-namestring target)))
        (fail "~a is there already: say overwrite to replace it" (file-namestring (uiop:parse-native-namestring target))))
      target)))

(defun kilobytes (count)
  "COUNT bytes the way a person reads them."
  (cond ((< count 1000) (format nil "~d B" count))
        ((< count 1000000) (format nil "~,1f KB" (/ count 1000)))
        (t (format nil "~,1f MB" (/ count 1000000)))))

(defun change (before after)
  "How AFTER compares with BEFORE, in whole per cent."
  (if (plusp before)
      (format nil "~@d%" (round (* 100 (- after before)) before))
      "0%"))

(nlk:define-contract compress
  (:doc "Make image files smaller with TinyPNG: PNG, JPEG, WebP, AVIF, JPEG XL and HEIC. Can also resize them and convert them to another type. Each result is saved beside its original (hero.png -> hero.min.png, or hero.webp when converted); overwrite replaces the original instead. The images are uploaded to tinify.com, and each one is one of the key's monthly compressions, one more when it is resized or converted.")
  ("paths" :array :of :string :required t :doc "the image files, absolute or relative to the session's folder")
  ("overwrite" :boolean :doc "write over the original, or over a result that is there already. The compression loses detail for good: only when the original is kept elsewhere, in git for example")
  ("convert" :string :options '("png" "jpeg" "webp" "avif" "jxl") :doc "save as this type instead")
  ("resize" :string :options '("scale" "fit" "cover" "thumb")
   :doc "scale: to a width or a height, in proportion. fit: inside width x height. cover: exactly width x height, cropped. thumb: like cover, for cut-outs on a plain background. Never enlarges")
  ("width" :integer :doc "pixels, for resize")
  ("height" :integer :doc "pixels, for resize")
  ("background" :string :doc "white, black or a hex colour like #1a2b3c, to fill transparency: needed to turn a transparent image into a JPEG")
  ("preserve" :array :of :string :doc "metadata to keep: copyright, creation, location. All of it is dropped otherwise"))

(defun request (call &key convert)
  "The JSON Tinify is asked with after the upload, or NIL when CALL wants the
image as it is. CONVERT is the type to convert to, or NIL."
  (let ((request (make-hash-table :test #'equal))
        (method (compress-resize call))
        (width (compress-width call))
        (height (compress-height call))
        (background (nlk:trimmed (or (compress-background call) "")))
        (preserve (remove-duplicates (coerce (or (compress-preserve call) '()) 'list) :test #'equal)))
    (dolist (side (list width height))
      (unless (or (null side) (<= 1 side 150000)) (fail "width and height are 1 to 150000 pixels, not ~a" side)))
    (cond ((and (null method) (or width height)) (fail "width and height need resize: scale, fit, cover or thumb"))
          ((null method))
          ((string= method "scale")
           (when (eq (null width) (null height)) (fail "resize scale takes a width or a height, not both")))
          ((not (and width height)) (fail "resize ~a takes both a width and a height" method)))
    (when method
      (setf (gethash "resize" request)
            (let ((resize (make-hash-table :test #'equal)))
              (setf (gethash "method" resize) method)
              (when width (setf (gethash "width" resize) width))
              (when height (setf (gethash "height" resize) height))
              resize)))
    (when convert
      (setf (gethash "convert" request)
            (nlk:json-object "type" (second (assoc convert +types+ :test #'string=)))))
    (when (plusp (length background))
      (unless (or (member background '("white" "black") :test #'string=)
                  (and (= 7 (length background)) (char= #\# (char background 0))
                       (every (lambda (c) (digit-char-p c 16)) (subseq background 1))))
        (fail "background is white, black or a six-digit hex colour like #1a2b3c, not ~s" background))
      (setf (gethash "transform" request) (nlk:json-object "background" background)))
    (when preserve
      (dolist (item preserve)
        (unless (member item '("copyright" "creation" "location") :test #'equal)
          (fail "preserve takes copyright, creation and location, not ~s" item)))
      (setf (gethash "preserve" request) (coerce preserve 'vector)))
    (and (plusp (hash-table-count request)) request)))

(defun compress-file (path call)
  "One image of CALL => (values LINE BEFORE AFTER COUNT): its line of the
answer, the bytes before and after when a file was written, the month's count."
  (let* ((source (source-file path))
         (octets (file-octets source))
         (type (or (image-type octets)
                   (fail "it is not a PNG, JPEG, WebP, AVIF, JPEG XL or HEIC image, so it was not sent")))
         (plain (if (string= type "heic") "jpeg" type))
         (wanted (or (compress-convert call) plain))
         (request (request call :convert (and (string/= wanted plain) wanted)))
         (target (target-file source type wanted (compress-overwrite call)))
         (before (length octets)))
    (multiple-value-bind (address output count) (upload octets)
      (let ((size (and (hash-table-p output) (gethash "size" output))))
        ;; Asked for nothing but smaller, and it is not: nothing to fetch.
        (when (and (null request) (string= type wanted) (integerp size) (>= size before))
          (return-from compress-file
            (values (format nil "~a: already as small as TinyPNG makes it (~a), left as it is" path (kilobytes before))
                    nil nil count))))
      (multiple-value-bind (image media-type width height latest) (download address request)
        (unless (and (equal media-type (second (assoc wanted +types+ :test #'string=)))
                     (equal wanted (image-type image)))
          (fail "TinyPNG answered ~a where a ~a was asked for, so nothing was written" (or media-type "no type") wanted))
        (nlk:write-file-atomically target image :mode :keep)
        (push target *targets*)
        (values (format nil "~a: ~a -> ~a (~a)~@[, ~a~], saved as ~a"
                        path (kilobytes before) (kilobytes (length image)) (change before (length image))
                        (and width height (format nil "~ax~a" width height))
                        (if (string= target source) "the same file" (file-namestring (uiop:parse-native-namestring target))))
                before (length image) (or latest count))))))

(defun compress-images (call)
  "tinypng_compress: every image of CALL in turn. One image's trouble is its
line; a refused key or a reached limit stops the rest, which are named."
  (handler-case
      (let* ((*targets* '())
             (paths (remove-duplicates (coerce (compress-paths call) 'list) :test #'equal :from-end t))
             (lines '()) (before 0) (after 0) (written 0) (count nil))
        (cond ((null paths) (fail "paths is empty: name the image files"))
              ((> (length paths) (setting :max-images))
               (fail "~d images are more than the tinypng section's max_images (~d) for one call: send them in parts"
                     (length paths) (setting :max-images))))
        (usable-key)
        (base-url)
        (request call)
        (loop for (path . rest) on paths
              do (handler-case
                     (multiple-value-bind (line from to latest) (compress-file path call)
                       (push line lines)
                       (when latest (setf count latest))
                       (when from (incf written) (incf before from) (incf after to)))
                   (account-stop (condition)
                     (push (format nil "~a: ~a" path (tinypng-error-detail condition)) lines)
                     (when rest (push (format nil "not sent: ~{~a~^, ~}" rest) lines))
                     (return))
                   (error (condition)
                     (push (format nil "~a: ~a" path (nlk:one-line (princ-to-string condition))) lines))))
        (scrub (format nil "~{~a~%~}~@[~a~%~]~@[compressions this month: ~d~]"
                       (nreverse lines)
                       (and (> written 1)
                            (format nil "~d images: ~a -> ~a (~a)" written (kilobytes before) (kilobytes after) (change before after)))
                       count)))
    (tinypng-error (condition) (scrub (tinypng-error-detail condition)))))
