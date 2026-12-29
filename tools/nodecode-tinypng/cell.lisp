;;;; cell.lisp --- the primer, the section, the /tinypng command, the declaration.
;;;;
;;;; SPDX-License-Identifier: MIT
;;;;
;;;; Config, a sibling top-level key:
;;;;   "tinypng": {"api_key_env": "TINIFY_API_KEY", "max_images": 20}
;;;; A vetoed section ("enabled": false) installs nothing. The key is read
;;;; from the environment variable api_key_env names (or, second, the
;;;; section's api_key) and sent only in the Authorization header.

(in-package #:nodecode-tinypng)

(defparameter +primer+
  "TinyPNG is available through the nodecode-tinypng cell: it makes image files smaller.
  tinypng_compress  paths, and optionally convert (png, jpeg, webp, avif, jxl), resize
                    (scale, fit, cover, thumb) with width and height, background,
                    preserve, overwrite.
How to work: each result is saved beside its original, hero.png -> hero.min.png, or
hero.webp when converted; then point the page at it. overwrite writes over the original,
and the detail lost does not come back: use it when the original is in git or the person
asked for it. For a web page, resize to the size it is shown at (twice that for sharp
screens) and convert to webp or avif in one call. The images are uploaded to tinify.com,
so leave out what the person would not send there. Each image is one compression of the
key's month, one more when it is resized or converted. SVG and GIF are not taken.
The operator checks the key and the month's count with /tinypng."
  "What (help :tinypng) answers while the cell runs.")

(defun read-settings (values table)
  "The declared VALUES, plus the key: the environment variable api_key_env
names first, a literal api_key second, NIL when neither holds one."
  (declare (ignore table))
  (flet ((filled (text) (let ((text (nlk:trimmed (or text "")))) (and (plusp (length text)) text))))
    (let ((name (filled (getf values :api-key-env))))
      (list* :api-key (or (and name (filled (nle::credential-env name))) (filled (getf values :api-key)))
             values))))

(defun run-command (args session-id)
  "One /tinypng invocation: the key checked, and the month's count, with
nothing compressed."
  (declare (ignore session-id))
  (if (string= "" (nlk:trimmed (or args "")))
      (handler-case (scrub (format nil "TinyPNG accepted the key~@[: ~d compressions this month~]" (check-account)))
        (tinypng-error (condition) (scrub (tinypng-error-detail condition))))
      (format nil "/tinypng takes nothing: it checks the key and reads the month's count. To compress, ask for it in words; it read ~s" args)))

(nle:define-cell tinypng
  (:section ("tinypng")
    (:guide "get a free API key at https://tinypng.com/developers and put it in the environment variable api_key_env names (TINIFY_API_KEY)")
    ("base_url" :string :default "https://api.tinify.com"
     :doc "where the Tinify API answers: https://, or http:// on this machine")
    ("api_key_env" :env :default "TINIFY_API_KEY"
     :doc "the environment variable holding the TinyPNG API key")
    ("api_key" :secret
     :doc "a key written here instead of named in api_key_env; the environment variable wins")
    ("timeout" :integer :default 120 :min 1
     :doc "how long one upload or download may take, in seconds")
    ("max_images" :integer :default 20 :min 1
     :doc "the most images one call sends")
    ("max_mb" :integer :default 50 :min 1
     :doc "the largest file sent, in MB; TinyPNG's own ceiling is 500"))
  (:settings #'read-settings)
  (:help :tinypng
         "tinypng: compress, resize and convert image files with TinyPNG - (help :tinypng)"
         +primer+)
  (:tool "tinypng_compress" (nlk:contract 'compress) #'compress-images)
  (:command "tinypng" 'run-command
            :description "TinyPNG: check the key and the month's count"
            :session nil))
