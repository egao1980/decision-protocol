(in-package #:decision-protocol/tests)

(defun %image ()
  (decision-protocol:make-decision-image
   :octets (make-array 4 :element-type '(unsigned-byte 8) :initial-contents '(137 80 78 71))
   :format :png))

(defun %first-answer (backend &rest request)
  (first (decision-protocol:decision-result-answers
          (decision-protocol:decide backend request))))

(deftest binary-options-put-true-first
  (dolist (criteria '((:false "no" :true "yes")
                      ((:false . "no") (:true . "yes"))
                      (:true "yes")
                      (:false "no")
                      nil))
    (ok (equal '(:true :false)
               (decision-protocol:question-options
                (decision-protocol:make-binary-question :id :q :criteria criteria)))))
  (ok (equal '(:yes :no)
             (decision-protocol:question-options
              (decision-protocol:make-binary-question
               :id :q :criteria '(:yes "a" :no "b"))))))

(deftest confidence-follows-the-question-type
  (flet ((confidence (question mass)
           (decision-protocol:answer-confidence
            (decision-protocol:make-decision-answer
             :question question
             :distribution (decision-protocol:make-probability-distribution
                            :mass mass)))))
    (let ((choice (decision-protocol:make-choice-question
                   :id :q :criteria '(:a "a" :b "b" :c "c")))
          (score (decision-protocol:make-ordinal-question
                  :id :q :criteria '("low" "mid" "high"))))
      (ok (= 1/4 (confidence choice '((:a . 1/2) (:b . 1/2) (:c . 0)))))
      (testing "score uses the distance from the most likely level"
        ;; D = (1+0+1)/3 = 2/3
        (ok (= 1/4 (confidence score '(("low" . 1/2) ("mid" . 1/2) ("high" . 0)))))
        (ok (= 0 (confidence score '(("low" . 1/2) ("mid" . 0) ("high" . 1/2)))))
        (ok (= 1 (confidence score '(("low" . 0) ("mid" . 1) ("high" . 0)))))))))

(deftest box-question-round-trip
  (let* ((region (decision-protocol:make-box-region
                  :top 1/4 :bottom 3/4 :left 1/10 :right 1/2))
         (backend (decision-protocol:make-mock-decision-backend
                   :answers (list (cons :mug (decision-protocol:make-box-answer
                                              :region region :confidence 9/10)))))
         (answer (%first-answer backend
                                :state (list (cons "photo" (%image)))
                                :questions '((:type :box :id :mug
                                              :instructions "the mug in `photo`")))))
    (ok (decision-protocol:box-answer-p answer))
    (ok (eq :mug (decision-protocol:question-id
                  (decision-protocol:decision-answer-question answer))))
    (ok (eq :box (decision-protocol:question-wire-type
                  (decision-protocol:decision-answer-question answer))))
    (ok (= 9/10 (decision-protocol:answer-confidence answer)))
    (ok (null (decision-protocol:decision-answer-distribution answer)))
    (ok (equal '(20 25 100 75)
               (multiple-value-list
                (decision-protocol:box-region-pixels region 200 100))))))

(deftest invalid-values-are-schema-errors
  (dolist (form (list (lambda ()
                        (decision-protocol:make-box-region
                         :top 1/2 :bottom 1/4 :left 0 :right 1))
                      (lambda ()
                        (decision-protocol:make-box-region
                         :top 0 :bottom 2 :left 0 :right 1))
                      (lambda ()
                        (decision-protocol:make-box-region
                         :top 0 :bottom nil :left 0 :right 1))
                      (lambda () (decision-protocol:make-decision-image))
                      (lambda ()
                        (decision-protocol:make-decision-image
                         :url "https://example.test/a.png" :octets #(1) :format :png))
                      (lambda ()
                        (decision-protocol:make-decision-image
                         :octets #(1) :format :gif))))
    (ok (signals (funcall form) 'decision-protocol:decision-schema-error))))

(deftest images-are-found-and-replaced-anywhere
  (let* ((image (%image))
         (table (make-hash-table :test 'equal))
         (content (list "a" (vector image 1) (cons "k" image) table)))
    (setf (gethash "photo" table) image)
    (ok (decision-protocol:content-has-image-p content))
    (ng (decision-protocol:content-has-image-p '("a" (1 . 2) #(3))))
    (let ((mapped (decision-protocol:map-content-images
                   (lambda (i) (declare (ignore i)) :ref) content)))
      (ok (equalp (list "a" (vector :ref 1) (cons "k" :ref))
                  (subseq mapped 0 3)))
      (ok (eq :ref (gethash "photo" (fourth mapped))))
      (testing "the original is untouched"
        (ok (eq image (gethash "photo" table)))))))

(deftest-parametrize missing-capability-is-unsupported
    ((capability request)
     :ids ("box" "image-in-state" "image-in-instructions" "image-in-criteria" "none")
     (:box (list :state "s" :questions '((:type :box :id :q :instructions "mug"))))
     (:images (list :state (list (cons "photo" (%image)))
                    :questions '((:type :noul :id :q :instructions "x"))))
     (:images (list :questions (list (list :type :noul :id :q
                                           :instructions (list "same as" (%image))))))
     (:images (list :questions (list (list :type :choice :id :q
                                           :criteria (list :a (%image) :b "b")))))
     (:none (list :allow-none t
                  :questions '((:type :choice :id :q :criteria (:a "a" :b "b"))))))
  (let ((backend (decision-protocol:make-mock-decision-backend
                  :capabilities '(:batch))))
    (ok (eq capability
            (handler-case (decision-protocol:decide backend request)
              (decision-protocol:decision-unsupported (c)
                (decision-protocol:decision-unsupported-capability c)))))))

(defclass %limited-backend (decision-protocol:mock-decision-backend) ())

(defmethod decision-protocol:backend-limit ((backend %limited-backend) model limit)
  (declare (ignore model))
  (getf '(:questions 2 :options 3 :levels 2) limit))

(deftest-parametrize limits-are-checked-before-the-call
    ((questions)
     :ids ("questions" "options" "levels")
     ((loop for id in '(:a :b :c) collect (list :type :noul :id id)))
     ('((:type :choice :id :q :criteria (:a "" :b "" :c "" :d ""))))
     ('((:type :score :id :q :criteria ("a" "b" "c")))))
  (ok (signals (decision-protocol:decide (make-instance '%limited-backend)
                                         (list :questions questions))
               'decision-protocol:decision-schema-error)))

(deftest refusal-leaves-the-other-answers
  (let* ((backend (decision-protocol:make-mock-decision-backend
                   :answers (list (cons :a (decision-protocol:make-refused-answer)))))
         (answers (decision-protocol:decision-result-answers
                   (decision-protocol:decide
                    backend '(:questions ((:type :noul :id :a) (:type :noul :id :b)))))))
    (ok (decision-protocol:refused-answer-p (first answers)))
    (ok (null (decision-protocol:answer-confidence (first answers))))
    (ng (decision-protocol:refused-answer-p (second answers)))
    (ok (= 2 (length answers)))))

(deftest none-probability-is-kept-beside-the-mass
  (let* ((backend (decision-protocol:make-mock-decision-backend
                   :handler (lambda (b q)
                              (declare (ignore b))
                              (decision-protocol:make-decision-answer
                               :question q
                               :none-probability 7/10
                               :distribution (decision-protocol:make-probability-distribution
                                              :mass '((:a . 1/2) (:b . 1/2)))))))
         (answer (%first-answer backend
                                :allow-none t
                                :questions '((:type :choice :id :q
                                              :criteria (:a "a" :b "b"))))))
    (ok (= 7/10 (decision-protocol:decision-answer-none-probability answer)))
    (ok (= 1/2 (%p (%mass answer) :a)))))

(deftest usage-and-rate-limit
  (ok (= 5 (decision-protocol:decision-usage-cached-input-tokens
            (decision-protocol:make-decision-usage :input-tokens 9 :cached-input-tokens 5))))
  (ok (= 0 (decision-protocol:decision-usage-cached-input-tokens
            (decision-protocol:make-decision-usage))))
  (let ((c (make-condition 'decision-protocol:decision-rate-limited :retry-after 3)))
    (ok (typep c 'decision-protocol:decision-unavailable))
    (ok (= 3 (decision-protocol:decision-rate-limited-retry-after c)))))

(deftest box-questions-have-no-options-to-permute
  (ok (signals (decision-protocol:permute
                (decision-protocol:make-mock-decision-backend)
                '(:questions ((:type :box :id :q :instructions "mug"))) :q)
               'decision-protocol:decision-schema-error)))
