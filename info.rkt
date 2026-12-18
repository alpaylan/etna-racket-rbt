#lang info
(define collection "RBT")
(define deps '("base"
               "rackcheck-lib"
               "property-language"
               "rackunit-lib"))
(define build-deps '("scribble-lib" "racket-doc" "rackunit-lib"))
(define scribblings '(("scribblings/RBT.scrbl" ())))
(define pkg-desc "Description Here")
(define version "0.0")
(define pkg-authors '(cerenmert))
(define license '(Apache-2.0 OR MIT))
