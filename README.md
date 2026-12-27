# decision-protocol

Lispy **CLOS** decision API for [cl-stack](https://github.com/egao1980/cl-stack) — typed batched probabilities (`noul` / `choice` / `score`) and boxes in images (`box`). Full mass is retained; never a label-only result.

| System | Role | Repo |
|--------|------|------|
| `decision-protocol` (`stack-decision`) | Protocol / API + in-tree mock | this repo |
| `decision-protocol/llm` | Decisions from any `llm-protocol` model with token log probabilities | this repo |
| `decision-backend-http` | Jev, Kev and other `/v1/systemone` servers, OpenAI Decisions | [repo](https://github.com/egao1980/decision-backend-http) |

`(answer-confidence answer)` is the Jev/Kev display confidence: `concentration`, `(pmax-1/k)/(1-1/k)`, for a choice; a distance-based value for a score; the model's own value for a box. It is **not** P(correct).

```lisp
(asdf:load-system "decision-protocol")

(let* ((backend (stack-decision:make-mock-decision-backend
                 :answers '((:risk . ((:allow . 4/5) (:deny . 1/5))))))
       (req (stack-decision:make-decision-request
             :state "tenant=acme"
             :questions (list (stack-decision:make-choice-question
                               :id :risk
                               :instructions "Allow this effect?"
                               :criteria '((:allow . "proceed")
                                           (:deny . "stop"))))
             :model :kev-latest))
       (result (stack-decision:decide backend req)))
  (stack-decision:decision-result-model result)) ; "kev-4b"
```

Question ids are caller metadata, not model input. Isolation: changing sibling instructions should not change another question's mass (except via shared `state`). The mock guarantees it; for a real model measure it, since batching can flip answers ([arXiv 2611.12521](https://arxiv.org/abs/2611.12521)). Alias models (`kev-latest`, `jev-latest`) resolve onto `decision-result-model`.

`decide` establishes `retry`, `use-value`, and per-question `skip-question`. `permute` (options in other orders) and `decide-separate` (one request per question) work on every backend (0.4.0): by default they call `decide` several times. `:permute` / `:separate` mean that the service does it in one call.

## Images, boxes, refusals, none (0.2.0)

`make-decision-image` (`:octets` + `:format :png`/`:jpeg`, or `:url`) goes anywhere in the state, in a list of instruction parts, or as a choice description.

```lisp
(let ((photo (stack-decision:make-decision-image :octets octets :format :jpeg)))
  (stack-decision:decide
   backend
   `(:state (("photo" . ,photo))
     :questions ((:type :noul :id :there :instructions "Is there a mug in `photo`?")
                 (:type :box :id :mug :instructions "the mug in `photo`")))))
```

- A box question always gets a `box-answer` (`box-answer-region`, `box-answer-confidence`), also for an absent object, so ask the `noul` beside it. `box-region-pixels` converts the fractions.
- `refused-answer`: the model refused this question; the others are answered. Its distribution is `NIL`, as for a box.
- `:allow-none t` on the request asks for `decision-answer-none-probability`, the probability that no option fits. It is not part of the mass.
- `check-decision-request` runs before each `decide`: a missing capability (`:box` `:images` `:audio` `:video` `:documents` `:none`) is `decision-unsupported`; more than `backend-limit` allows (`:questions` `:options` `:levels`) is `decision-schema-error`.
- `decision-rate-limited` (a `decision-unavailable`) carries `retry-after`. `decision-usage-cached-input-tokens` is part of the input tokens.
- For backend authors: `map-content-images` replaces images with the wire form, `content-has-image-p` finds them.

## Audio, video, PDF (0.4.0)

```lisp
(stack-decision:make-decision-media :kind :audio :media-type "audio/wav" :octets octets)
(stack-decision:make-decision-media :kind :document :url "https://example.com/invoice.pdf")
```

They go into the state like an image. A backend without `:audio`, `:video` or `:documents` signals `decision-unsupported` before the call. For backend authors: `map-content-media`, `content-media-kinds`; `decision-image` is a `decision-media`.

## Any LLM as a decision model (0.3.0)

```lisp
(asdf:load-system "decision-protocol/llm")

(decision-protocol/llm:make-llm-decision-backend
 (llm-protocol-openai:make-openai-compat-backend :base-url "http://127.0.0.1:8020/v1"))
```

It letters the options, lets the model generate one token and reads the probabilities of the letters. One request per question, at most 20 options, text only. The probabilities are raw: fit a temperature with eval-protocol before you set thresholds. A model that thinks first does not work; its first token is no letter, which is a `decision-schema-error`.

```lisp
(asdf:test-system "decision-protocol")
```

Offline demo (mock backend, isolation + concentration ≠ P(correct)):

```bash
sbcl --load examples/batch.lisp
```

## License

MIT
