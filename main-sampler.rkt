#lang racket/base

(module+ main
  (require racket/cmdline)
  (require racket/dict)
  (require rackcheck)
  (require rackcheck/shrink-tree)
  (require json)
  (require "src/Sampling.rkt")
  (require "src/Serialization.rkt")

  ;; One sampled value, as etna-cli v0.2.0's `sample` capability expects
  ;; (input-stream.schema.json): a JSON array of {"value", "time"}
  ;; objects, the value in the workload's case format so the `test`
  ;; runner can consume it.
  (define (quick-sample gen n)
    (jsexpr->string
     (for/list ([i (in-range n)])
       (define start (current-inexact-monotonic-milliseconds))
       (define v (shrink-tree-val (gen (current-pseudo-random-generator) i)))
       (define elapsed (- (current-inexact-monotonic-milliseconds) start))
       (make-hash `((value . ,(value->case-string v))
                    (time . ,(format "~ams" elapsed)))))))

  (command-line
   #:program "rackcheck-bespoke"
   #:args info

   (define property (list-ref info 0))
   (define tests (string->number (list-ref info 1)))
   (define props
     `(
       ; Rackcheck properties
       ("InsertValid"        . ,sample_InsertValid)
       ("DeleteValid"        . ,sample_DeleteValid)
       ("InsertPost"         . ,sample_InsertPost)
       ("DeletePost"         . ,sample_DeletePost)
       ("InsertModel"        . ,sample_InsertModel)
       ("DeleteModel"        . ,sample_DeleteModel)
       ("InsertInsert"       . ,sample_InsertInsert)
       ("InsertDelete"       . ,sample_InsertDelete)
       ("DeleteInsert"       . ,sample_DeleteInsert)
       ("DeleteDelete"       . ,sample_DeleteDelete)
       )
     )


   (displayln (quick-sample (dict-ref props property) tests)))
  )
