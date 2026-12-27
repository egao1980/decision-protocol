(in-package #:decision-protocol/tests)

(defun %llm (alternatives &optional seen)
  "A mock LLM whose first token has ALTERNATIVES; prompts are pushed on SEEN."
  (llm-protocol:make-mock-llm-backend
   :handler (lambda (backend turns &rest args)
              (declare (ignore backend args))
              (when seen
                (push (llm-protocol:turn-text (car (last turns))) (car seen)))
              (llm-protocol:make-llm-response
               :model "tiny-1"
               :usage (llm-protocol:make-llm-usage :input-tokens 10 :output-tokens 1)
               :logprobs (list alternatives)))))

(defun %ln (p) (log (float p 1d0)))

(defun %near-p (a b) (< (abs (- a b)) 1d-9))

(deftest llm-letters-become-mass
  (let* ((seen (list nil))
         (backend (decision-protocol/llm:make-llm-decision-backend
                   (%llm (list (cons "A" (%ln 1/2)) (cons " B" (%ln 1/5))
                               (cons "B" (%ln 1/10)) (cons "The" (%ln 1/5)))
                         seen)))
         (result (decision-protocol:decide
                  backend '(:state "The mug is cracked."
                            :questions ((:type :choice :id :route :instructions "Next?"
                                         :criteria (:refund "money back" :ignore "nothing"))
                                        (:type :noul :id :ok :instructions "Broken?"
                                         :criteria (:false "whole" :true "cracked"))
                                        (:type :score :id :mood :criteria ("calm" "angry"))))))
         (answers (decision-protocol:decision-result-answers result)))
    (testing "tokens for one letter are added, others ignored, the rest normalized"
      (ok (%near-p 5/8 (%p (%mass (first answers)) :refund)))
      (ok (%near-p 3/8 (%p (%mass (first answers)) :ignore))))
    (testing "A is yes whatever the order of the criteria"
      (ok (%near-p 5/8 (%p (%mass (second answers)) :true)))
      (ok (search "A) yes: cracked" (second (car seen))))
      (ok (search "B) no: whole" (second (car seen)))))
    (ok (%near-p 3/8 (decision-protocol:decision-answer-score (third answers))))
    (testing "one request per question; siblings are not in the prompt"
      (ok (= 3 (length (car seen))))
      (ng (search "Broken?" (third (car seen)))))
    (ok (equal "tiny-1" (decision-protocol:decision-result-model result)))
    (ok (= 30 (decision-protocol:decision-usage-input-tokens
               (decision-protocol:decision-result-usage result))))))

(deftest llm-without-a-letter-is-an-error
  (let ((backend (decision-protocol/llm:make-llm-decision-backend
                  (%llm (list (cons "<think>" 0d0)))))
        (questions '((:type :noul :id :a) (:type :noul :id :b))))
    (ok (signals (decision-protocol:decide backend (list :questions questions))
                 'decision-protocol:decision-schema-error))
    (testing "skip-question leaves it out"
      (ok (null (decision-protocol:decision-result-answers
                 (handler-bind ((decision-protocol:decision-schema-error
                                  #'decision-protocol:skip-question))
                   (decision-protocol:decide backend (list :questions questions)))))))))

(defclass %no-logprobs (llm-protocol:llm-backend) ())

(deftest llm-limits
  (ok (signals (decision-protocol/llm:make-llm-decision-backend
                (make-instance '%no-logprobs))
               'decision-protocol:decision-unsupported))
  (ok (signals (decision-protocol:decide
                (decision-protocol/llm:make-llm-decision-backend (%llm nil))
                (list :questions (list (list :type :choice :id :q
                                             :criteria (loop for i below 21
                                                             collect (cons i "x"))))))
               'decision-protocol:decision-schema-error)))
