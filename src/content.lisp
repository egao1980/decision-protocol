(in-package #:decision-protocol)

;;; Media. State, instructions and choice criteria may hold DECISION-MEDIA
;;; objects at any depth; a backend replaces them with its own wire form.

(defclass decision-media ()
  ((kind :initarg :kind :reader decision-media-kind)
   (octets :initarg :octets :reader decision-media-octets :initform nil)
   (url :initarg :url :reader decision-media-url :initform nil)
   (media-type :initarg :media-type :reader decision-media-type :initform nil))
  (:documentation
   "A file for the model to look at: KIND is :image, :audio, :video or
    :document. OCTETS, or a URL that the service fetches. MEDIA-TYPE is a MIME
    type, or NIL for an image URL of unknown format."))

(defun decision-media-p (object)
  (typep object 'decision-media))

(defun %check-source (octets url)
  (unless (if octets (null url) url)
    (error 'decision-schema-error :message "media needs either :octets or :url")))

(defun make-decision-media (&key kind octets url media-type)
  "Audio, video or a document. MEDIA-TYPE is the real type of the file, for
   example \"audio/wav\"; a document is \"application/pdf\" when left out.
   For an image use MAKE-DECISION-IMAGE."
  (%check-source octets url)
  (let ((prefix (case kind
                  (:audio "audio/")
                  (:video "video/")
                  (:document "application/")
                  (t (error 'decision-schema-error
                            :message (format nil "media kind must be :audio, :video or :document, got ~s"
                                             kind)))))
        (type (or media-type (and (eq kind :document) "application/pdf"))))
    (unless (and (stringp type) (eql (length prefix) (mismatch prefix type)))
      (error 'decision-schema-error
             :message (format nil "~(~a~) needs a ~a media type, got ~s"
                              kind prefix type)))
    (make-instance 'decision-media
                   :kind kind :octets octets :url url :media-type type)))

(defclass decision-image (decision-media)
  ((kind :initform :image)
   (octets :reader decision-image-octets)
   (url :reader decision-image-url)
   (format :initarg :format :reader decision-image-format :initform nil))
  (:documentation
   "A still image: OCTETS with FORMAT (:png or :jpeg), or a URL.
    A backend that cannot fetch URLs signals DECISION-UNSUPPORTED."))

(defun decision-image-p (object)
  (typep object 'decision-image))

(defun make-decision-image (&key octets url format)
  "Give OCTETS and FORMAT (:png or :jpeg), or URL."
  (%check-source octets url)
  (when (and octets (not (member format '(:png :jpeg))))
    (error 'decision-schema-error
           :message (format nil "image format must be :png or :jpeg, got ~s" format)))
  (make-instance 'decision-image
                 :octets octets :url url :format format
                 :media-type (and format (format nil "image/~(~a~)" format))))

(defun map-content-media (function content)
  "Copy CONTENT with each DECISION-MEDIA replaced by (FUNCTION media).
   Walks conses, general vectors and hash-table values. Other objects are shared."
  (labels ((walk (object)
             (typecase object
               (decision-media (funcall function object))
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

(defun map-content-images (function content)
  "MAP-CONTENT-MEDIA for the images only."
  (map-content-media (lambda (media)
                       (if (decision-image-p media)
                           (funcall function media)
                           media))
                     content))

(defun content-media-kinds (content)
  "The kinds of DECISION-MEDIA in CONTENT, each once, in order of appearance."
  (let ((kinds nil))
    (map-content-media (lambda (media)
                         (pushnew (decision-media-kind media) kinds)
                         media)
                       content)
    (nreverse kinds)))

(defun content-has-image-p (content)
  "True when CONTENT holds a DECISION-IMAGE at any depth."
  (and (member :image (content-media-kinds content)) t))
