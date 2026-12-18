#lang racket/base

;; The `test` capability of etna-cli v0.2.0: replay recorded cases
;; against the (unmutated or mutated) program.  It reads the `${inputs}`
;; file — one s-expression list of cases, in the witnesses' textual
;; format — runs `${property}` over them in order, stops at the first
;; failure, and prints one campaign-result JSON line.

(module+ main
  (require racket/cmdline)
  (require racket/dict)
  (require racket/match)
  ;; "src/Impl.rkt" defines the Maybe monad's `apply`; the runner needs
  ;; racket/base's to apply a property to its argument list.
  (require (except-in "src/Impl.rkt" apply))
  (require "src/Spec.rkt")
  (require "src/Serialization.rkt")

  (command-line
   #:program "rbt-test"
   #:args info

   (define inputs-path (list-ref info 0))
   (define property (list-ref info 1))

   (define props
     `(
       ("InsertValid"        . ,prop_InsertValid)
       ("DeleteValid"        . ,prop_DeleteValid)
       ("InsertPost"         . ,prop_InsertPost)
       ("DeletePost"         . ,prop_DeletePost)
       ("InsertModel"        . ,prop_InsertModel)
       ("DeleteModel"        . ,prop_DeleteModel)
       ("InsertInsert"       . ,prop_InsertInsert)
       ("InsertDelete"       . ,prop_InsertDelete)
       ("DeleteInsert"       . ,prop_DeleteInsert)
       ("DeleteDelete"       . ,prop_DeleteDelete)
       )
     )

   (define prop (dict-ref props property))
   (define arity (procedure-arity prop))

   (define cases
     (with-input-from-file inputs-path
       (lambda ()
         (define in (read))
         (unless (list? in)
           (error 'main-test "expected a list of cases, got: ~s" in))
         in)))

   (define start (current-inexact-monotonic-milliseconds))

   ;; One case: 'pass, 'discard (its precondition doesn't hold), or a
   ;; failure carrying the case in the textual format, so the output's
   ;; counterexample can itself be replayed.
   (define (run-case case)
     (with-handlers ([values (lambda (e) (list 'fail (exn-message e) #f))])
       (define args (case->args arity case))
       (define r (apply prop args))
       (cond
         [(nothing? r) 'discard]
         [(or (equal? r #t) (equal? r (just #t))) 'pass]
         [else (list 'fail #f (args->case-string args))])))

   (define (run-cases cases)
     (let loop ([cases cases] [tests 0] [discarded 0])
       (match cases
         ['() (list 'passed tests discarded #f)]
         [(cons case rest)
          (match (run-case case)
            ['discard (loop rest tests (add1 discarded))]
            ['pass (loop rest (add1 tests) discarded)]
            [(list 'fail reason case-string)
             (list 'found_bug tests discarded (or case-string reason))])])))

   (match-define (list status tests discarded counterexample) (run-cases cases))

   (emit-campaign-result status tests discarded
                          (- (current-inexact-monotonic-milliseconds) start)
                          counterexample)
   )
  )
