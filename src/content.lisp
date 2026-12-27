(in-package #:decision-protocol)

;;; Images. State, instructions and choice criteria may hold DECISION-IMAGE
;;; objects at any depth; a backend replaces them with its own wire form.

(defclass decision-image ()
  ((octets :initarg :octets :reader decision-image-octets :initform nil)
   (url :initarg :url :reader decision-image-url :initform nil)
   (format :initarg :format :reader decision-image-format :initform nil))
  (:documentation
   "A still image: OCTETS with FORMAT (:png or :jpeg), or a URL.
    A backend that cannot fetch URLs signals DECISION-UNSUPPORTED."))

(defun decision-image-p (object)
  (typep object 'decision-image))

(defun make-decision-image (&key octets url format)
  "Give OCTETS and FORMAT (:png or :jpeg), or URL."
  (unless (if octets (null url) url)
    (error 'decision-schema-error :message "an image needs either :octets or :url"))
  (when (and octets (not (member format '(:png :jpeg))))
    (error 'decision-schema-error
           :message (format nil "image format must be :png or :jpeg, got ~s" format)))
  (make-instance 'decision-image :octets octets :url url :format format))

(defun map-content-images (function content)
  "Copy CONTENT with each DECISION-IMAGE replaced by (FUNCTION image).
   Walks conses, general vectors and hash-table values. Other objects are shared."
  (labels ((walk (object)
             (typecase object
               (decision-image (funcall function object))
               (cons (cons (walk (car object)) (walk (cdr object))))
               ((vector t) (map 'vector #'walk object))
               (hash-table
                (let ((copy (make-hash-table :test (hash-table-test object))))
                  (maphash (lambda (key value)
                             (setf (gethash key copy) (walk value)))
                           object)
                  copy))
               (t object))))
    (walk content)))

(defun content-has-image-p (content)
  "True when CONTENT holds a DECISION-IMAGE at any depth."
  (map-content-images (lambda (image)
                        (declare (ignore image))
                        (return-from content-has-image-p t))
                      content)
  nil)
