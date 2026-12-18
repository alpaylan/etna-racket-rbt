#lang racket

;; The trial runners behind the ProplangBespoke and ParallelBespoke
;; strategies.  They drive property-language properties the way
;; property-language's own `run-loop` and `parallel-run-loop` do, but
;; report a campaign-result JSON line (etna-cli v0.2.0) whose
;; counterexample is the workload's case format — property-language
;; prints the generator's environment hash, which cannot be replayed —
;; and they honour the seed etna-cli passes through
;; `current-solve-seed`: the same seed reproduces the same tests count
;; and the same counterexample.

(provide property
         run-loop
         parallel-run-loop
         current-solve-seed)

(require racket/future
         racket/match
         rackcheck/shrink-tree
         (except-in property-language run-loop parallel-run-loop)
         "Serialization.rkt")

;; The seed etna-cli passed the trial (`--seed`), or #f for an
;; unseeded one.
(define current-solve-seed (make-parameter #f))

;; The size schedule of property-language's loops: input n scales its
;; generators with round(log2(n+1)).
(define (size-of n)
  (inexact->exact (round (log (+ n 1) 2))))

;; The generator of an unseeded trial: the process's own, as
;; property-language's loops draw from it.
;; A seeded trial gets its own generator, so the same seed generates
;; the same inputs.
(define (make-trial-rng [seed (current-solve-seed)])
  (if seed
      (let ([rng (make-pseudo-random-generator)])
        (parameterize ([current-pseudo-random-generator rng])
          (random-seed seed))
        rng)
      (current-pseudo-random-generator)))

;; Draw one input from a rackcheck generator.
(define (pl-sample g rng n)
  (shrink-tree-val (g rng n)))

;; The Forall variables of a property, in binding order.
(define (prop-vars p)
  (match p
    [(Forall var _ body) (cons var (prop-vars body))]
    [(Implies _ body) (prop-vars body)]
    [_ '()]))

;; A failing input's environment, as the property's argument list.
(define (env->args p env)
  (for/list ([var (in-list (prop-vars p))])
    (dict-ref env var)))

;; One campaign-result line for a finished trial.
(define (emit-outcome status passed discards elapsed env p)
  (cond
    [(eq? status 'found_bug)
     (emit-campaign-result "found_bug" (add1 passed) discards elapsed
                           (args->case-string (env->args p env)))]
    [(and (zero? passed) (positive? discards))
     (emit-campaign-result "gave_up" passed discards elapsed)]
    [else
     (emit-campaign-result "passed" passed discards elapsed)]))

;; ;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

;; Sequential trials, like property-language's run-loop but seeded
;; through make-trial-rng.
(define (run-loop tests p)
  (define start (current-inexact-monotonic-milliseconds))
  (define rng (make-trial-rng))
  (define (elapsed) (- (current-inexact-monotonic-milliseconds) start))
  (let/ec done
    (let loop ([n 0] [passed 0] [discards 0])
      (if (= n tests)
          (begin
            (emit-campaign-result (if (and (zero? passed) (positive? discards))
                                      "gave_up"
                                      "passed")
                                  passed discards (elapsed))
            (done))
          (with-handlers
              ([exn:break?
                ;; etna's timeout SIGTERM arrives as a break: report the
                ;; trial as cut short, with the counts so far, instead of
                ;; letting the break kill the process without a result.
                (lambda (_)
                  (emit-campaign-result "timed_out" passed discards (elapsed))
                  (done))])
            (let-values ([(res env) (generate-and-check p pl-sample rng (size-of n))])
              (case res
                [(fail) (emit-campaign-result "found_bug" (add1 passed) discards (elapsed)
                                               (args->case-string (env->args p env)))
                         (done)]
                [(pass) (loop (add1 n) (add1 passed) discards)]
                [(discard) (loop (add1 n) passed (add1 discards))])))))))

;; ;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

;; A finished worker's share of a trial: whether it found a bug, the
;; inputs that passed and discarded, and the failing environment.
(struct worker-result (foundbug? passed discards env))

;; Unseeded parallel trials: property-language's counter-based scheme,
;; each future claiming inputs from a shared counter from its own
;; generator, stopping early once any future finds a bug.
(define (legacy-worker p tests counter found?)
  (define rng (make-pseudo-random-generator))
  (let loop ([passed 0] [discards 0])
    (define n (box-faa! counter 1))
    (cond
      [(>= n tests) (worker-result #f passed discards #f)]
      [(unbox found?) (worker-result #f passed discards #f)]
      [else
       (let-values ([(res env) (generate-and-check p pl-sample rng (size-of n))])
         (case res
           [(fail) (set-box! found? #t)
                   (worker-result #t passed discards env)]
           [(pass) (loop (add1 passed) discards)]
           [(discard) (loop passed (add1 discards))]))])))

(define (box-faa! b n)
  (define m (unbox b))
  (if (box-cas! b m (+ m n))
      m
      (box-faa! b n)))

;; A seeded trial needs every input to draw from its own generator, so
;; that who runs which input doesn't matter: input n is generated by a
;; generator seeded with `(seed + n) mod 2^31`.
(define (index-rng seed n)
  (define rng (make-pseudo-random-generator))
  (parameterize ([current-pseudo-random-generator rng])
    (random-seed (modulo (+ seed n) (expt 2 31))))
  rng)

;; Run one input of a seeded trial.
(define (run-one-input p seed n)
  (let-values ([(res env) (generate-and-check p pl-sample (index-rng seed n) (size-of n))])
    (case res
      [(fail) (list 'fail n env)]
      [(pass) (list 'pass)]
      [(discard) (list 'discard)])))

;; Seeded parallel trials: rounds of `workers` inputs, each input a
;; future.  A round's results are folded in input order and the run
;; stops at the end of the first round holding a failure, so the same
;; seed finds the same counterexample with the same counts however the
;; futures interleave.
(define (seeded-parallel-run tests p workers seed)
  (let loop ([round 0] [passed 0] [discards 0])
    (define base (* round workers))
    (if (>= base tests)
        (values 'passed passed discards #f)
        (let* ([end (min tests (+ base workers))]
               [fs (build-list (- end base)
                               (lambda (i) (future (lambda ()
                                                     (run-one-input p seed (+ base i))))))]
               [outcomes (for/list ([f (in-list fs)]) (touch f))])
          (let fold ([os outcomes] [passed passed] [discards discards])
            (match os
              ['() (loop (add1 round) passed discards)]
              [(cons (list 'fail _ env) _)
               (values 'found_bug passed discards env)]
              [(cons (list 'pass) rest)
               (fold rest (add1 passed) discards)]
              [(cons (list 'discard) rest)
               (fold rest passed (add1 discards))]))))))

;; Unseeded parallel trials: merge the workers' shares like
;; property-language does.
(define (legacy-parallel-run tests p workers)
  (define counter (box 0))
  (define found? (box #f))
  (define merged
    (for/fold ([acc (worker-result #f 0 0 #f)])
              ([f (in-list (build-list workers (λ (_) (future (λ ()
                                                               (legacy-worker p tests counter found?))))))])
      (define r (touch f))
      (worker-result (or (worker-result-foundbug? acc) (worker-result-foundbug? r))
                     (+ (worker-result-passed acc) (worker-result-passed r))
                     (+ (worker-result-discards acc) (worker-result-discards r))
                     (or (worker-result-env acc) (worker-result-env r)))))
  (values (if (worker-result-foundbug? merged) 'found_bug 'passed)
          (worker-result-passed merged)
          (worker-result-discards merged)
          (worker-result-env merged)))

(define (parallel-run-loop tests p [workers (processor-count)])
  (define start (current-inexact-monotonic-milliseconds))
  (define seed (current-solve-seed))
  (with-handlers
      ([exn:break?
        ;; etna's timeout SIGTERM arrives as a break: report the trial as
        ;; cut short rather than killed without a result.  The workers'
        ;; counts are lost with the futures, so report none.
        (lambda (_)
          (emit-campaign-result "timed_out" 0 0
                                (- (current-inexact-monotonic-milliseconds) start)))])
    (define-values (status passed discards env)
      (if seed
          (seeded-parallel-run tests p workers seed)
          (legacy-parallel-run tests p workers)))
    (emit-outcome status passed discards
                  (- (current-inexact-monotonic-milliseconds) start)
                  env p)))
