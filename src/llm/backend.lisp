(in-package #:decision-protocol/llm)

;;; Decisions from a model without a decision endpoint: letter the options, let
;;; it generate one token, and read the probabilities of the letters.

(defparameter *llm-decision-instructions*
  "Answer the question about the given state. Reply with the letter of the best option and nothing else."
  "System prompt of LLM-DECISION-BACKEND.")

(defparameter +letters+ "ABCDEFGHIJKLMNOPQRST")

(defclass llm-decision-backend (dec:decision-backend)
  ((llm :initarg :llm :reader llm-decision-llm)
   (default-model :initarg :default-model :reader llm-decision-default-model
                  :initform nil))
  (:documentation
   "One request to LLM per question, so questions cannot affect each other.
    The probabilities are the model's raw ones: calibrate them before use
    (eval-protocol FIT-TEMPERATURE). A model that thinks before it answers does
    not work: its first token is not a letter."))

(defun make-llm-decision-backend (llm &key default-model)
  "LLM is an llm-protocol backend with the :LOGPROBS feature."
  (unless (llm:backend-supports-p llm :logprobs)
    (error 'dec:decision-unsupported
           :capability :logprobs
           :message "the LLM backend does not report token log probabilities"))
  (make-instance 'llm-decision-backend :llm llm :default-model default-model))

(defmethod dec:backend-supports-p ((backend llm-decision-backend) capability)
  (and (member capability '(:batch :separate)) t))

(defmethod dec:backend-limit ((backend llm-decision-backend) model limit)
  (declare (ignore model))
  ;; OpenAI-compatible servers report at most 20 alternatives for a token.
  (case limit
    ((:options :levels) (length +letters+))))

(defmethod dec:resolve-model ((backend llm-decision-backend) model)
  (or model
      (llm-decision-default-model backend)
      (llm:backend-model (llm-decision-llm backend))))

(defun %plain-text (value)
  (if (stringp value) value (prin1-to-string value)))

(defun %option-lines (question)
  "One line per option, in the order of QUESTION-OPTIONS."
  (let ((criteria (dec:question-criteria question)))
    (flet ((description (option)
             (if (consp (first criteria))
                 (cdr (assoc option criteria :test #'equal))
                 (getf criteria option))))
      (loop for option in (dec:question-options question)
            for letter across +letters+
            for text = (etypecase question
                         (dec:binary-question
                          (format nil "~:[no~;yes~]~@[: ~a~]"
                                  (eq option (first (dec:question-options question)))
                                  (description option)))
                         (dec:choice-question
                          (format nil "~(~a~)~@[: ~a~]" option (description option)))
                         (dec:ordinal-question option))
            collect (format nil "~c) ~a" letter text)))))

(defun %prompt (state question)
  (format nil "State:~%~a~2%Question: ~a~%~{~a~%~}~%Letter:"
          (%plain-text (or state ""))
          (%plain-text (dec:question-instructions question))
          (%option-lines question)))

(defun %letter-mass (alternatives options)
  "Sum the probabilities of the tokens that spell each option's letter. A letter
   outside the reported alternatives has mass 0: it is less likely than all of
   them. → NIL when no letter was reported."
  (let ((mass (make-array (length options) :initial-element 0d0)))
    (loop for (token . logprob) in alternatives
          for text = (string-trim '(#\Space #\Newline #\Tab) token)
          for index = (and (= 1 (length text))
                           (position (char text 0) +letters+))
          when (and index (< index (length options)))
            do (incf (aref mass index) (exp (float logprob 1d0))))
    (when (some #'plusp mass)
      (loop for option in options
            for p across mass
            collect (cons option p)))))

(defun %ask (backend model state question)
  (llm:generate (llm-decision-llm backend)
                (list (llm:system-turn *llm-decision-instructions*)
                      (llm:user-turn (%prompt state question)))
                :model model
                :settings '(:max-tokens 1 :temperature 0 :top-logprobs 20)))

(defun %answer (response question)
  (let ((mass (%letter-mass (first (llm:llm-response-logprobs response))
                            (dec:question-options question))))
    (unless mass
      (error 'dec:decision-schema-error
             :question question
             :message (format nil "the model did not answer with a letter: ~s"
                              (mapcar #'car (first (llm:llm-response-logprobs response))))))
    (dec:make-decision-answer
     :question question
     :distribution (dec:make-probability-distribution
                    :mass (dec:normalize-mass mass)))))

(defmethod dec:decide ((backend llm-decision-backend) request)
  (let* ((request (dec:coerce-decision-request request))
         (model (dec:resolve-model backend (dec:decision-request-model request)))
         (input 0) (output 0) (cached 0))
    (flet ((answer (question)
             (let* ((response (%ask backend model (dec:decision-request-state request)
                                    question))
                    (usage (llm:llm-response-usage response)))
               (when usage
                 (incf input (or (llm:llm-usage-prompt-tokens usage) 0))
                 (incf cached (or (llm:llm-usage-cache-read-tokens usage) 0))
                 (incf output (or (llm:llm-usage-output-tokens usage) 0)))
               (setf model (or (llm:llm-response-model response) model))
               (%answer response question))))
      (let ((answers (dec:map-decision-questions (dec:decision-request-questions request)
                                                 #'answer)))
        (dec:make-decision-result
         :model model
         :answers answers
         :usage (dec:make-decision-usage :input-tokens input
                                         :cached-input-tokens cached
                                         :output-tokens output))))))

(defmethod dec:decide-separate ((backend llm-decision-backend) request)
  ;; Every question already has its own request.
  (dec:decide backend request))
