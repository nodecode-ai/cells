;;;; render.lisp --- Notion's objects read down to text: rich text, properties, blocks.
;;;;
;;;; SPDX-License-Identifier: MIT
;;;;
;;;; A page's properties become "Name: value" lines, a block becomes one
;;;; markdown-like line (a heading's #, a list item's -, a to-do's [x]), and a
;;;; file, image or video is named by its caption, not its signed URL. What
;;;; this file does not know is still said, by its type, rather than dropped.

(in-package #:nodecode-notion)

(defun field (object &rest keys)
  "The value at KEYS down OBJECT's decoded JSON objects, NIL for a missing
key or a JSON null."
  (dolist (key keys)
    (setf object (and (hash-table-p object) (gethash key object))))
  (if (eq object :null) nil object))

(defun items (object &rest keys)
  "The JSON array at KEYS as a list, empty when there is none."
  (let ((found (apply #'field object keys)))
    (if (and (vectorp found) (not (stringp found))) (coerce found 'list) '())))

(defun blank-p (value)
  "True when VALUE is no string, or one with nothing but blanks."
  (not (and (stringp value) (plusp (length (nlk:trimmed value))))))

(defun plain (rich)
  "RICH, an array of rich text objects, as its plain text."
  (format nil "~{~a~}" (mapcar (lambda (part) (or (field part "plain_text")
                                                  (field part "text" "content") ""))
                               (if (listp rich) rich (coerce rich 'list)))))

(defun names (list)
  "The name of every object in LIST, joined with commas."
  (format nil "~{~a~^, ~}" (remove nil (mapcar (lambda (o) (or (field o "name") (field o "id"))) list))))

(defun date-text (date)
  "A Notion date object as start, or start -> end."
  (and date (format nil "~a~@[ -> ~a~]" (field date "start") (field date "end"))))

(defun number-text (value)
  "VALUE, a JSON number, as short text."
  (cond ((integerp value) (princ-to-string value))
        ((realp value) (string-right-trim "." (string-right-trim "0" (format nil "~,4f" value))))
        (t nil)))

(defun property-text (property)
  "One property value as text, NIL when it is empty."
  (let* ((type (field property "type"))
         (value (field property type))
         (text
           (cond ((member type '("title" "rich_text") :test #'equal) (plain (items property type)))
                 ((equal type "number") (number-text value))
                 ((member type '("select" "status") :test #'equal) (field value "name"))
                 ((equal type "multi_select") (names (items property type)))
                 ((equal type "date") (date-text value))
                 ((equal type "checkbox") (if (eq value t) "yes" "no"))
                 ((member type '("url" "email" "phone_number" "created_time" "last_edited_time") :test #'equal)
                  (and (stringp value) value))
                 ((member type '("people" "files") :test #'equal) (names (items property type)))
                 ((member type '("created_by" "last_edited_by") :test #'equal) (or (field value "name") (field value "id")))
                 ((equal type "relation")
                  (let ((ids (mapcar (lambda (o) (field o "id")) (items property type))))
                    (and ids (format nil "~{~a~^, ~}~:[~; (more)~]" ids (eq t (field property "has_more"))))))
                 ((equal type "unique_id") (format nil "~@[~a-~]~a" (field value "prefix") (field value "number")))
                 ((equal type "formula")
                  (let ((kind (field value "type")))
                    (cond ((equal kind "date") (date-text (field value "date")))
                          ((equal kind "boolean") (if (eq t (field value "boolean")) "yes" "no"))
                          ((equal kind "number") (number-text (field value "number")))
                          (t (let ((v (field value kind))) (and v (princ-to-string v)))))))
                 ((equal type "rollup")
                  (let ((kind (field value "type")))
                    (cond ((equal kind "number") (number-text (field value "number")))
                          ((equal kind "date") (date-text (field value "date")))
                          ((equal kind "array") (format nil "~d item~:p" (length (items value "array"))))
                          (t nil))))
                 ((equal type "verification") (field value "state"))
                 (t (format nil "[~a]" type)))))
    (and (not (blank-p text)) (nlk:one-line text))))

(defun title-of (object)
  "The title of a page or data source: its title-type property, or its
own title array."
  (or (let ((title (items object "title"))) (and title (plain title)))
      (let ((properties (field object "properties")))
        (and (hash-table-p properties)
             (loop for property being the hash-values of properties
                   when (equal (field property "type") "title")
                     return (plain (items property "title")))))
      ""))

(defun title-property-name (properties)
  "The name of the title-type property in PROPERTIES, a schema or a page's values."
  (and (hash-table-p properties)
       (loop for name being the hash-keys of properties using (hash-value property)
             when (equal (field property "type") "title")
               return name)))

(defun property-lines (object)
  "OBJECT's properties as Name: value strings, the title first, empty ones left out."
  (let ((properties (field object "properties")) (lines '()))
    (when (hash-table-p properties)
      (maphash (lambda (name property)
                 (let ((text (property-text property)))
                   (when text
                     (push (cons (if (equal (field property "type") "title") 0 1)
                                 (format nil "~a: ~a" name text))
                           lines))))
               properties))
    (mapcar #'cdr (stable-sort (sort lines #'string< :key #'cdr) #'< :key #'car))))

(defun object-line (object)
  "A page or data source from a search or a query as one line."
  (let ((kind (field object "object")))
    (format nil "~a ~a - ~a~@[ - ~a~]~@[ (edited ~a)~]~:[~; [in trash]~]"
            (if (equal kind "data_source") "data source" (or kind "?"))
            (field object "id")
            (let ((title (title-of object))) (if (blank-p title) "(untitled)" (nlk:one-line title)))
            (field object "url")
            (let ((edited (field object "last_edited_time")))
              (and (stringp edited) (subseq edited 0 (min 10 (length edited)))))
            (or (eq t (field object "in_trash")) (eq t (field object "archived"))))))

(defun block-line (block)
  "One block as one markdown-like line, NIL for a block with nothing to say."
  (let* ((type (field block "type"))
         (value (field block type))
         (text (plain (items value "rich_text")))
         (caption (plain (items value "caption")))
         (line
           (cond ((equal type "paragraph") text)
                 ((equal type "heading_1") (format nil "# ~a" text))
                 ((equal type "heading_2") (format nil "## ~a" text))
                 ((equal type "heading_3") (format nil "### ~a" text))
                 ((equal type "bulleted_list_item") (format nil "- ~a" text))
                 ((equal type "numbered_list_item") (format nil "1. ~a" text))
                 ((equal type "to_do") (format nil "- [~:[ ~;x~]] ~a" (eq t (field value "checked")) text))
                 ((equal type "toggle") (format nil "> ~a" text))
                 ((equal type "quote") (format nil "> ~a" text))
                 ((equal type "callout") (format nil "> ~@[~a ~]~a" (field value "icon" "emoji") text))
                 ((equal type "code") (format nil "```~@[~a~]~%~a~%```" (field value "language") text))
                 ((equal type "equation") (format nil "$~a$" (field value "expression")))
                 ((equal type "divider") "---")
                 ((equal type "child_page") (format nil "[page] ~a (~a)" (field value "title") (field block "id")))
                 ((equal type "child_database") (format nil "[database] ~a (~a)" (field value "title") (field block "id")))
                 ((member type '("bookmark" "embed" "link_preview") :test #'equal)
                  (format nil "[~a] ~a~@[ - ~a~]" type (field value "url") (and (not (blank-p caption)) caption)))
                 ((member type '("image" "video" "file" "pdf" "audio") :test #'equal)
                  (format nil "[~a~@[: ~a~]]" type (or (and (not (blank-p caption)) caption) (field value "name"))))
                 ((equal type "table") (format nil "[table, ~d column~:p]" (or (field value "table_width") 0)))
                 ((equal type "table_row")
                  (format nil "| ~{~a~^ | ~} |" (mapcar #'plain (items value "cells"))))
                 ((member type '("column_list" "column" "synced_block" "breadcrumb" "table_of_contents") :test #'equal) nil)
                 (t (format nil "[~a]" type)))))
    (cond ((and (null line) (eq t (field block "has_children")))
           (format nil "[~a] (has children: ~a)" type (field block "id")))
          ((null line) nil)
          ((eq t (field block "has_children"))
           (format nil "~a  (has children: ~a)" line (field block "id")))
          (t line))))
