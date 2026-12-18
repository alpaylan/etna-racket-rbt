#lang racket

;; The textual form of one RBT test case, shared by the `solve` runner
;; (its counterexamples), the `test` runner (its `${inputs}`) and the
;; `sample` runner (its values), so a counterexample recorded by one can
;; be replayed by another.  The form is the one of `etna.toml`'s
;; witnesses: `E` for the empty tree, `(T c l k v r)` for a node with
;; color `B` or `R`, and one case holding a property's arguments in
;; order — a bare tree for a single-argument property, a flat list
;; otherwise, e.g. `((T B E -1 0 E) 0 2 0)`.

(provide tree->case-string
         args->case-string
         value->case-string
         case->args
         emit-campaign-result)

(require racket/match
         racket/string
         json
         "Impl.rkt")

;; color A -> string
(define (color->case-string c)
  (if (B? c) "B" "R"))

;; tree A -> string
(define (tree->case-string t)
  (match t
    [(E) "E"]
    [(T c l k v r)
     (format "(T ~a ~a ~a ~a ~a)"
             (color->case-string c)
             (tree->case-string l)
             (~s k)
             (~s v)
             (tree->case-string r))]))

;; one generated argument (a tree or a number) -> string
(define (arg->case-string a)
  (cond
    [(or (E? a) (T? a)) (tree->case-string a)]
    [(number? a) (format "~s" a)]
    [else (error 'arg->case-string "unsupported case argument: ~s" a)]))

;; The arguments of a property, in order, as one case.
(define (args->case-string args)
  (match args
    [(list arg) (arg->case-string arg)]
    [_ (format "(~a)" (string-join (map arg->case-string args) " "))]))

;; A sampled value: the samplers of "Sampling.rkt" return the argument
;; list for multi-argument properties and the argument itself for
;; single-argument ones.
(define (value->case-string v)
  (if (list? v) (args->case-string v) (args->case-string (list v))))

;; One element of a case s-expression -> a color.  The witnesses write
;; colors bare (`B`, `R`); one hand-written one wraps them (`(B)`,
;; `(R)`), the way Racket prints the structs, so both read back.
(define (sexp->color s)
  (match s
    ['B (B)] ['R (R)]
    [(list 'B) (B)] [(list 'R) (R)]
    [else (error 'sexp->color "unsupported case color: ~s" s)]))

;; One element of a case s-expression -> a tree or a number.  The empty
;; tree reads back from `E` and, the way Racket prints it, `(E)`.
(define (sexp->arg s)
  (match s
    ['E (E)]
    [(list 'E) (E)]
    [(? number?) s]
    [(list 'T c l k v r) (T (sexp->color c) (sexp->arg l) k v (sexp->arg r))]
    [else (error 'sexp->arg "unsupported case element: ~s" s)]))

;; One case s-expression -> the property's arguments, in order.  A
;; single-argument property takes its argument bare, the others take a
;; flat list of them.
(define (case->args arity c)
  (if (= arity 1)
      (list (sexp->arg c))
      (map sexp->arg c)))

;; One campaign-result JSON line on stdout, per etna-cli v0.2.0's
;; campaign-result schema; `counterexample` is present only when a case
;; fails.
(define (emit-campaign-result status tests discarded time-ms [counterexample #f] [status-reason #f])
  (define fields
    `((status . ,(format "~a" status))
      (tests . ,tests)
      (discarded . ,discarded)
      (time . ,(format "~ams" time-ms))))
  (displayln
   (jsexpr->string
    (make-hash
     (append
      (if counterexample `((counterexample . ,counterexample)) '())
      (if status-reason `((status_reason . ,status-reason)) '())
      fields)))))
