(in-package #:decision-protocol/tests)

(defun %media (kind &optional type)
  (decision-protocol:make-decision-media :kind kind :octets #(1 2) :media-type type))

(deftest media-kinds-and-types
  (ok (equal "application/pdf"
             (decision-protocol:decision-media-type (%media :document))))
  (ok (equal "image/png" (decision-protocol:decision-media-type (%image))))
  (ok (eq :image (decision-protocol:decision-media-kind (%image))))
  (ok (equalp #(137 80 78 71) (decision-protocol:decision-media-octets (%image))))
  (dolist (form (list (lambda () (%media :audio))
                      (lambda () (%media :audio "video/mp4"))
                      (lambda () (%media :video "audio/wav"))
                      (lambda () (%media :image "image/png"))
                      (lambda () (decision-protocol:make-decision-media
                                  :kind :audio :media-type "audio/wav"))))
    (ok (signals (funcall form) 'decision-protocol:decision-schema-error))))

(deftest media-in-content
  (let ((content (list (cons "call" (%media :audio "audio/wav"))
                       (vector (%image) (%media :audio "audio/mp3")))))
    (ok (equal '(:audio :image) (decision-protocol:content-media-kinds content)))
    (ok (null (decision-protocol:content-media-kinds '("a" 1))))
    (testing "map-content-images leaves the audio"
      (ok (equal '(:audio)
                 (decision-protocol:content-media-kinds
                  (decision-protocol:map-content-images
                   (constantly "image") content)))))))

(deftest-parametrize media-needs-its-capability
    ((media capability)
     :ids ("audio" "video" "document")
     ((%media :audio "audio/wav") :audio)
     ((%media :video "video/mp4") :video)
     ((%media :document) :documents))
  (ok (eq capability
          (handler-case
              (decision-protocol:decide
               (decision-protocol:make-mock-decision-backend :capabilities '(:batch :images))
               (list :state media :questions '((:type :noul :id :q))))
            (decision-protocol:decision-unsupported (c)
              (decision-protocol:decision-unsupported-capability c))))))

;;; A backend with DECIDE only: PERMUTE and DECIDE-SEPARATE are the defaults.

(defclass %plain-backend (decision-protocol:decision-backend)
  ((seen :initform nil :accessor %seen)))

(defmethod decision-protocol:decide ((backend %plain-backend) request)
  (let ((questions (decision-protocol:decision-request-questions
                    (decision-protocol:coerce-decision-request request))))
    (push questions (%seen backend))
    (decision-protocol:make-decision-result
     :model "plain-1"
     :usage (decision-protocol:make-decision-usage :input-tokens 7)
     ;; Prefers the first option: the order matters.
     :answers (loop for question in questions
                    for options = (decision-protocol:question-options question)
                    collect (decision-protocol:make-decision-answer
                             :question question
                             :distribution
                             (decision-protocol:make-probability-distribution
                              :mass (loop for option in options
                                          for first = t then nil
                                          collect (cons option
                                                        (if first
                                                            3/4
                                                            (/ 1/4 (1- (length options))))))))))))

(deftest separate-by-default
  (let* ((backend (make-instance '%plain-backend))
         (result (decision-protocol:decide-separate
                  backend '(:state "s" :questions ((:type :noul :id :a)
                                                   (:type :noul :id :b))))))
    (ok (equal '(1 1) (mapcar #'length (%seen backend))))
    (ok (equal '(:a :b)
               (mapcar (lambda (answer)
                         (decision-protocol:question-id
                          (decision-protocol:decision-answer-question answer)))
                       (decision-protocol:decision-result-answers result))))
    (ok (equal "plain-1" (decision-protocol:decision-result-model result)))
    (ok (= 14 (decision-protocol:decision-usage-input-tokens
               (decision-protocol:decision-result-usage result))))))

(deftest permute-by-default
  (let ((request '(:state "s" :questions ((:type :choice :id :q
                                           :criteria (:a "" :b "" :c ""))
                                          (:type :noul :id :other)))))
    (flet ((orders (n)
             (mapcar (lambda (answer)
                       (decision-protocol:question-options
                        (decision-protocol:decision-answer-question answer)))
                     (decision-protocol:permute (make-instance '%plain-backend)
                                                request :q :n-perm n))))
      (ok (equal '((:a :b :c) (:b :c :a)) (orders 2)))
      (ok (equal '((:a :b :c) (:b :c :a) (:c :a :b)) (orders 9))))
    (testing "the mass follows the option names, so a bias to the first shows"
      (ok (equal '(3/4 1/8)
                 (mapcar (lambda (answer) (%p (%mass answer) :a))
                         (decision-protocol:permute (make-instance '%plain-backend)
                                                    request :q :n-perm 2)))))
    (ok (signals (decision-protocol:permute (make-instance '%plain-backend) request :other)
                 'decision-protocol:decision-unsupported))
    (ok (signals (decision-protocol:permute (make-instance '%plain-backend) request :none)
                 'decision-protocol:decision-schema-error))))
