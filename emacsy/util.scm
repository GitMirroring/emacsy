;;; Emacsy --- An embeddable Emacs-like library using GNU Guile
;;;
;;; Copyright (C) 2012, 2013 Shane Celis <shane.celis@gmail.com>
;;;
;;; This file is part of Emacsy.
;;;
;;; Emacsy is free software: you can redistribute it and/or modify
;;; it under the terms of the GNU General Public License as published by
;;; the Free Software Foundation, either version 3 of the License, or
;;; (at your option) any later version.
;;;
;;; Emacsy is distributed in the hope that it will be useful,
;;; but WITHOUT ANY WARRANTY; without even the implied warranty of
;;; MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
;;; GNU General Public License for more details.
;;;
;;; You should have received a copy of the GNU General Public License
;;; along with Emacsy.  If not, see <http://www.gnu.org/licenses/>.

(define-module (emacsy util)
  #:use-module (ice-9 optargs)
  #:use-module (oop goops)
  #:use-module (ice-9 pretty-print)
  #:use-module (ice-9 receive)
  #:use-module (srfi srfi-1)
  #:use-module (debugging assert)
  #:use-module (system repl error-handling)
  #:export (define-class-with-doc
             continue-command-loop?
             debug-on-error?
             string-case
             repeat
             in-out
             incr!
             decr!
             cons!
             repeat-func
             emacsy-time
             find-first
             alist-values
             alist-keys
             intersect-order
             rcar
             rcdr
             emacsy-log-info
             member-ref
             in-out-guard
             run-thunk
             vector=
             with-backtrace*
             emacsy-log-error
             emacsy-log-trace
             pretty-string
             emacsy-log-debug
             list-insert!
             read-from-string
             object-tracker
             emacsy-log-warning))

;;; Commentary:

;;@section Utility Module

;;The [[util]] module is a grab bag of all sorts of miscellaneous
;;functionality.  Rather than defining it here in one place.  I thought
;;it'd be best to define each piece where it is actually introduced and
;;used.

;; Code:

;; I want to get rid of this state if I can.
(define continue-command-loop? (make-unbound-fluid))

(define debug-on-error? #f)


(define-macro (define-class-with-doc name supers docs . rest)
  "Define a class named @var{name}, with superclasses @var{supers}, with
documentation @var{docs}."
  `(begin
     (define-class ,name ,supers ,@rest)
     (set-object-property! ,name 'documentation ,docs)))

(define-syntax string-case
  (syntax-rules (else)
    ((_ str (else e1 ...))
     (begin e1 ...))
    ((_ str (e1 e2 ...))
     (when (string=? str e1) e2 ...))
    ((_ str (e1 e2 ...) c1 ...)
     (if (string=? str e1)
         (begin e2 ...)
         (string-case str c1 ...)))))

(define-syntax repeat
  (syntax-rules ()
    ((repeat c e ...)
     (repeat-func c (lambda () e ...)))))

(define-syntax in-out
  (syntax-rules ()
    ((in-out in thunk out)
     (in-out-guard (lambda () in)
                   (lambda () thunk)
                   (lambda () out)))
    ((in-out in thunk out pass-keys)
     (in-out-guard (lambda () in)
                   (lambda () thunk)
                   (lambda () out)
                   pass-keys))))

;;; \noindent There's a lot of information being
;;;
;;;
;;;
;;; \subsection*{Utilities}
;;; The [[incr!]] macro is just a little bit of syntactic sugar.
;;;

(define-syntax incr!
  (syntax-rules ()
    ((incr! variable inc)
     (begin
       (set! variable (+ variable inc))
       variable))
    ((incr! variable)
     (incr! variable 1))))

(define-syntax decr!
  (syntax-rules ()
    ((decr! variable inc)
     (incr! variable (- inc)))
    ((decr! variable)
     (decr! variable 1))))

(define-syntax cons!
  (syntax-rules ()
    ((cons! elm list)
     (begin
       (set! list (cons elm list))
       list))))

(define pp pretty-print)

(define (repeat-func count func)
  (if (<= count 0)
      #f
      (begin
        (func)
        (repeat-func (1- count) func))))

;;; This defines the class [[<event>]].  It relies on [[emacsy-time]] that
;;; I'm going to place in a utilities module, which will be mostly a
;;; bucket of miscellaneous things that any module might end up making use
;;; of.
(define (emacsy-time)
  (exact->inexact (/ (tms:clock (times)) internal-time-units-per-second)))
;;; The procedure [[find-first]] is similar to [[find]]; however,
;;; [[(find-first f (x . xs))]] returns the first [[(f x)]] that not false
;;; rather than the first [[x]] for which [[(f x)]] is true.

(define (find-first f lst)
  "Return the first result @var{f} which must not be @code{#f}; Return
@var{#f} if no @var{f} is found."
  (if (null? lst) #f
      (or (f (car lst))
          (find-first f (cdr lst)))))

(define (alist-values alist)
  (map cdr alist))

(define (alist-keys alist)
  (map car alist))

(define (intersect-order list ordered-list)
  "Return the intersection of @var{list} and @var{ordered-list}, ordered
according to @var{ordered-list}."
  (filter (lambda (x) (memq x list))
          ordered-list))

;;; I use some procedures to access the last item of a list, which I call
;;; the [[rcar]], and the tail of the list with respect to its end instead
;;; of its head [[rcdr]].  These aren't efficient and should be replaced
;;; later.

(define (rcar lst)
  (car (reverse lst)))

(define (rcdr lst)
  (reverse (cdr (reverse lst))))

(define (emacsy-log-info format-msg . args)
  (apply format (current-error-port) format-msg args)
  (newline (current-error-port)))

;;; [[member-ref]] returns the index of the element in the list if there
;;; is one.

(define (member-ref x list)
  (let ((sublist (member x list)))
    (if sublist
        (- (length list) (length sublist))
        #f)))

;;; This macro requires a procedure [[in-out-guard]] defined in the
;;; [[util]] module.

(define* (in-out-guard in thunk out #:optional (pass-keys '(quit quit-command)))
  (run-thunk in)
  ;if debug-on-error?
  ;; Don't run this as robustly so that we can debug the errors
  ;; more easily.
  (when #f
    (receive (result . my-values) (run-thunk thunk)
    (run-thunk out)
    (apply values result my-values)))

  (receive (result . my-values)
      (catch #t
        (if debug-on-error?
            (lambda ()
              (call-with-error-handling thunk #:pass-keys pass-keys))
            thunk)
        (lambda (key . args)
          (run-thunk out)
          (apply throw key args)))
    (run-thunk out)
    (apply values result my-values)))

;; Make code a little more obvious.
(define (run-thunk t)
  (t))

(define (vector= a b)
  (assert (vector? a) (vector? b) report: "vector= ")
  (let ((len (vector-length a)))
   (and (= (vector-length a) (vector-length b))
        (let loop ((i 0))
          (if (>= i len)
              #t
              (if (= (vector-ref a i) (vector-ref b i))
               (loop (1+ i))
               #f))))))

;;; @subsection What is a command?

(define* (with-backtrace* thunk #:optional (no-backtrace-for-keys '()))
  (with-throw-handler
   #t
   thunk
   (lambda (key . args)
     (when (not (memq key no-backtrace-for-keys))
       (emacsy-log-error
        "ERROR: Throw to key `~a' with args `~a'." key args)
       (backtrace)))))

;;; We don't want to tie the embedders hands, so for any error output it
;;; ought to go through [[emacsy-log-error]].

(define (emacsy-log-error format-msg . args)
  (apply format (current-error-port) format-msg args)
  (newline (current-error-port)))

(define (emacsy-log-trace format-msg . args)
  (apply format (current-error-port) format-msg args)
  (newline (current-error-port)))

;;; Let's define a convenience procedure to [[pretty-print]] to a string.

(define (pretty-string obj)
  (call-with-output-string (lambda (port) (pretty-print obj port))))

(define (emacsy-log-debug format-msg . args)
  (apply format (current-error-port) format-msg args)
  (newline (current-error-port)))

(define (list-insert! lst k val)
  "Insert val into list such that (list-ref list k) => val."
  (receive (pre post) (split-at! lst k)
    (append! pre (list val) post)))

(define (read-from-string string)
  "parse @var{string} into an expression."
  (call-with-input-string string (lambda (port) (read port))))

;;; So let's write it.  (This functionality has been baked into
;;; completing-read with the [[#:to-string]] keyword argument.)

;; object-tracker :: (a -> b) -> ((a -> b), (b -> a))
(define (object-tracker a->b)
  (define (swap-cons c)
    (cons (cdr c) (car c)))
  (let ((cache (make-hash-table)))
    (values
     (lambda (x)
       (let ((y (a->b x)))
         (if (hash-ref cache y)
             (emacsy-log-warning "object-tracker has a duplicate for pairs ~a ~a" (cons x y) (swap-cons (hash-get-handle cache y))))
         (hash-set! cache y x)
         y))
     (lambda (y)
       (or (hash-ref cache y) y)))))

;;; And if we have warning, we emit then through [[emacsy-log-warning]].
(define (emacsy-log-warning format-msg . args)
  (apply format (current-error-port) format-msg args)
  (newline (current-error-port)))
