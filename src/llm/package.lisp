(defpackage #:decision-protocol/llm
  (:use #:cl)
  (:local-nicknames (#:dec #:decision-protocol)
                    (#:llm #:llm-protocol))
  (:export #:llm-decision-backend
           #:make-llm-decision-backend
           #:llm-decision-llm
           #:llm-decision-default-model
           #:*llm-decision-instructions*))
