#lang racket/base

(module+ main
  (require racket/cmdline)
  (require racket/list)
  (require racket/dict)
  (require rackcheck)
  (require (submod rackcheck/prop private))
  (require "src/Serialization.rkt")
  (require (only-in "src/Runner.rkt" current-solve-seed))
  (require (prefix-in rc: "Strategies/RackcheckBespoke.rkt"))
  (require (prefix-in pl: "Strategies/ProplangBespoke.rkt"))
  (require (prefix-in prl: "Strategies/ParallelBespoke.rkt"))

  (command-line
   #:program "etna-rbt"
   #:args info
   (define property (list-ref info 0))
   (define strategy-longform (list-ref info 1))
   (define strategy (case strategy-longform
                      [("RackcheckBespoke" "rc") "rc"]
                      [("ProplangBespoke" "pl") "pl"]
                      [("ParallelBespoke" "prl") "prl"]
                      (else (error "Unknown strategy"))))

   ;; `--seed N`: etna-cli v0.2.0 passes each trial a reproducible seed
   ;; (an integer below 2^31).  Without it the trial runs unseeded, as
   ;; before.
   (define seed
     (cond
       [(index-of info "--seed") =>
        (lambda (i)
          (define n (string->number (list-ref info (add1 i))))
          (unless (and (integer? n) (<= 0 n) (< n (expt 2 31)))
            (error 'main "--seed needs an integer below 2^31"))
          n)]
       [else #f]))

   (define search-key (string-append strategy ":" property))
   ; Dynamically load the property from the strategy file

   (define tests 4000000)
   (define config
     (if seed
         ;; Rackcheck's own seeding API: the same seed reproduces the
         ;; same search, so the same tests count and the same
         ;; counterexample.
         (make-config #:tests tests
                      #:deadline (+ (current-inexact-milliseconds) (* 240 1000))
                      #:seed seed)
         (make-config #:tests tests #:deadline (+ (current-inexact-milliseconds) (* 240 1000)))))

   (define (check-rackcheck-property p)
     (define start (current-inexact-monotonic-milliseconds))
     (define res (check config p))
     (define elapsed (- (current-inexact-monotonic-milliseconds) start))
     ;; The shrunk arguments are the minimal counterexample; either way
     ;; the case is printed in the witnesses' format, so the `test`
     ;; runner can replay it.  A falsified search may have ended in an
     ;; exception rather than a false property — rackcheck's check
     ;; treats one as a failure — so report it as the status reason.
     ;; A break, though, is etna's SIGTERM (a timeout): Racket raises it
     ;; as exn:break and the check's property wrapper catches it like a
     ;; falsification, so a search cut short by the timeout would be
     ;; reported as a bug.  Report what actually happened.
     (case (result-status res)
       [(falsified)
        (cond
          [(exn:break? (result-e res))
           (emit-campaign-result "timed_out" (result-tests-run res) 0 elapsed)]
          [else
           (emit-campaign-result "found_bug" (result-tests-run res) 0 elapsed
                                  (args->case-string (or (result-args/smallest res)
                                                         (result-args res)))
                                  (let ([e (result-e res)])
                                    (and e (exn-message e))))])]
       [(passed)
        (emit-campaign-result "passed" (result-tests-run res) 0 elapsed)]
       [(timed-out)
        (emit-campaign-result "timed_out" (result-tests-run res) 0 elapsed)]))

   (define (check-tartarus-property p) (p tests))

   (define checker-fn (case strategy
                        [("rc") check-rackcheck-property]
                        [("pl") check-tartarus-property]
                        [("prl") check-tartarus-property]
                        (else (error "Unknown strategy"))))

   (define props
     `(
       ; Rackcheck properties
       ("rc:InsertValid"        . ,rc:test_prop_InsertValid)
       ("rc:DeleteValid"        . ,rc:test_prop_DeleteValid)
       ("rc:InsertPost"         . ,rc:test_prop_InsertPost)
       ("rc:DeletePost"         . ,rc:test_prop_DeletePost)
       ("rc:InsertModel"        . ,rc:test_prop_InsertModel)
       ("rc:DeleteModel"        . ,rc:test_prop_DeleteModel)
       ("rc:InsertInsert"       . ,rc:test_prop_InsertInsert)
       ("rc:InsertDelete"       . ,rc:test_prop_InsertDelete)
       ("rc:DeleteInsert"       . ,rc:test_prop_DeleteInsert)
       ("rc:DeleteDelete"       . ,rc:test_prop_DeleteDelete)
       ; Proplang properties
       ("pl:InsertValid"        . ,pl:test_prop_InsertValid)
       ("pl:DeleteValid"        . ,pl:test_prop_DeleteValid)
       ("pl:InsertPost"         . ,pl:test_prop_InsertPost)
       ("pl:DeletePost"         . ,pl:test_prop_DeletePost)
       ("pl:InsertModel"        . ,pl:test_prop_InsertModel)
       ("pl:DeleteModel"        . ,pl:test_prop_DeleteModel)
       ("pl:InsertInsert"       . ,pl:test_prop_InsertInsert)
       ("pl:InsertDelete"       . ,pl:test_prop_InsertDelete)
       ("pl:DeleteInsert"       . ,pl:test_prop_DeleteInsert)
       ("pl:DeleteDelete"       . ,pl:test_prop_DeleteDelete)
       ; Parallel properties
       ("prl:InsertValid"        . ,prl:test_prop_InsertValid)
       ("prl:DeleteValid"        . ,prl:test_prop_DeleteValid)
       ("prl:InsertPost"         . ,prl:test_prop_InsertPost)
       ("prl:DeletePost"         . ,prl:test_prop_DeletePost)
       ("prl:InsertModel"        . ,prl:test_prop_InsertModel)
       ("prl:DeleteModel"        . ,prl:test_prop_DeleteModel)
       ("prl:InsertInsert"       . ,prl:test_prop_InsertInsert)
       ("prl:InsertDelete"       . ,prl:test_prop_InsertDelete)
       ("prl:DeleteInsert"       . ,prl:test_prop_DeleteInsert)
       ("prl:DeleteDelete"       . ,prl:test_prop_DeleteDelete)
       )
     )

   ;; The seed reaches the property-language strategies through the
   ;; runner's parameter.
   (parameterize ([current-solve-seed seed])
     (checker-fn (dict-ref props search-key)))
  )
)
