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

;;; Commentary:

;;@section emacsy event

;;One of the idioms we want to capture from Emacs is this.
;;
;;@verbatim
;;  (define-key global-map "M-f" 'some-command)
;;@end verbatim
;;
;;They [[keymap]] and [[command]] module will deal with most of the
;;above, except for the [[kbd]] procedure.  That's something events will
;;be concerned with.  One may define a converter for a [[kbd-entry]] to
;;an event of the proper type.  Note that a [[kbd-string]] is broken
;;into multiple [[kbd-entries]] on whitespace boundaries, e.g., ``C-x
;;C-f'' is a [[kbd-string]] that when parsed becomes two [[kbd-entries]]
;;``C-x'' and ``C-f''.

;;; Code:

(define-module (emacsy event)
  #:use-module (ice-9 q)
  #:use-module (ice-9 regex)
  #:use-module (ice-9 optargs)
  #:use-module (ice-9 match)
  #:use-module (oop goops)
  #:use-module (emacsy util)
  #:export (define-kbd-converter
             <event>
             discrete-event?
             time
             <modifier-key-event>
             modifier-keys
             <key-event>
             command-char
             <mouse-event>
             position
             button
             state
             <mouse-drag-event>
             strip-off-modifier-keys
             modifier-char->symbol
             register-kbd-converter
             kbd
             kbd->events
             canonize-event!
             event->kbd
             modifier-symbol->char
             event?
             key-event?
             mouse-event?
             up-mouse-event?
             down-mouse-event?
             drag-mouse-event?
             click-mouse-event?
             motion-mouse-event?
             canonize-event!
             <dummy-event>))

(define-syntax define-kbd-converter
  (syntax-rules ()
    ((define-kbd-converter (name args ...) expr ...)
     (begin (define* (name args ...)
              expr ...)
            (register-kbd-converter 'name name)))
    ((define-kbd-converter name value)
     (begin (define* name value)
            (register-kbd-converter 'name name)))))

(define-class-with-doc <event> ()
  "Basic event class."
  (time #:getter time #:init-thunk (lambda () (emacsy-time)))
  (discrete-event? #:getter discrete-event? #:init-keyword #:discrete-event? #:init-value #t))

(define-class-with-doc <modifier-key-event> (<event>)
  "Event for capturing modifier keys."
  (modifier-keys #:getter modifier-keys
                 #:init-keyword #:modifier-keys
                 #:init-value '()))

(define-class-with-doc <key-event> (<modifier-key-event>)
  "Event for capturing key strokes, including the modifier keys."
  (command-char #:getter command-char
                #:init-keyword #:command-char))

(define-class-with-doc <mouse-event> (<event>)
  "Event for capturing mouse events."
  (modifier-keys #:getter modifier-keys #:init-keyword #:modifier-keys #:init-value '())
  (position #:getter position #:init-keyword #:position)
  (button #:getter button #:init-keyword #:button)
  (state #:getter state #:init-keyword #:state))

(define-class-with-doc <drag-mouse-event> (<mouse-event>)
  "Event for capturing mouse drag events."
  (rect #:getter rect #:init-keyword #:rect))

;; A dummy event, useful to record when used ;;; temporal macros.
;;
;; @c This should probably be placed in the [[kbd-macro]] module.
(define-class <dummy-event> (<event>))

;; Now we have the function [[kbd-entry->key-event]].  [[kbd]] needs to
;; know about this and any other converter function.  So let's register it.
(define kbd-converter-functions '())

(define char-set:requires-shift-key (char-set-union
                                     char-set:symbol
                                     char-set:upper-case
                                     (char-set-delete char-set:punctuation
                                        ;punctuation = !"#%&'()*,-./:;?@[\\]_{}
                                         #\. #\; #\[ #\] #\, #\' #\\)))

;; Let's write the converter for the [[<key-event>]] class that will
;; accept the same kind of strings that Emacs does.  If the [[kbd-entry]]
;; does not match the event-type, we return false [[#f]].
(define (kbd-entry->key-event kbd-entry)
  (match (strip-off-modifier-keys kbd-entry)
    ((mod-keys kbd-entry)
     (let ((regex "^([^ ]|RET|DEL|ESC|TAB|SPC)$"))
       (let ((match (string-match regex kbd-entry)))
         (if match
             (let* ((char (string->command-char (match:substring match 1))))
               (make <key-event> #:command-char char #:modifier-keys mod-keys))
             #f))))))

(define (get-modifier-keys str)
      (if str
          (map modifier-char->symbol
               (filter (lambda (x) (not (char=? x #\-))) (string->list str)))
          '()))

(define (strip-off-modifier-keys kbd-entry)
  "Parse the kbd-entry and strip off the modifier-keys and return the kbd-entry
and a list of modifier keys."
  (let ((regex "^(([ACHMsS]-)*)(.*)$"))
    (let ((match (string-match regex kbd-entry)))
      (if match
          (let ((mod-keys (get-modifier-keys (match:substring match 1))))
            (list mod-keys (match:substring match 3)))
          (list '() kbd-entry)))))

;; For the modifier keys, we are going to emulate Emacs to a fault.
(define (modifier-char->symbol char)
  (case char
    ((#\A) 'alt)
    ((#\C) 'control)
    ((#\H) 'hyper)
    ((#\M) 'meta)
    ((#\s) 'super)
    ((#\S) 'shift)
    (else (warn (format #f "Invalid character for modifier key: ~a" char))
          #f)))

(define (string->command-char str)
  (if (= (string-length str) 1)
      ;; One character string, return first character; simple!
      (string-ref str 0)
      (string-case str
                   ("RET" #\cr)
                   ("DEL" #\del)
                   ("ESC" #\esc)
                   ("TAB" #\tab)
                   ("SPC" #\space)
                   (else (warn (format #f "Invalid command character: ~a" str)) ))))

(define (register-kbd-converter function-name function)
  (set! kbd-converter-functions
        (assq-set! kbd-converter-functions function-name function)))

;;; Our code doesn't account for duplicate modifier keys.  For the keymap,
;;; we want a unique identifier of an event.  Rather than massaging the
;;; conversion while in its string form, it seems reasonable to convert
;;; the [[kbd-entry]] into an event, then make the event canonical, then
;;; convert back into a string.  [[kbd]] will look like this:
(define* (kbd key-string #:optional (canonical? #t))
  (if canonical?
      (map event->kbd (map canonize-event! (kbd->events key-string)))
      (map event->kbd (kbd->events key-string))))

(define (kbd-entry->event kbd-entry)
    (or (find-first (lambda (f) (f kbd-entry))
                 (alist-values kbd-converter-functions))
        (throw 'invalid-kbd-entry kbd-entry)))

(define (kbd->events kbd-string)
  (let ((kbd-entries (string-tokenize kbd-string)))
        (map kbd-entry->event kbd-entries)))

(define-method (canonize-event! (event <key-event>))
  ;;; <event:Deal with shift key.>=
  (if (memq 'shift (modifier-keys event))
      (if (char-set-contains? char-set:requires-shift-key (command-char event))
          ;; Remove extraneous shift.
          (slot-set! event 'modifier-keys (delq 'shift (modifier-keys event)))
          ;; No shift required, but there is a shift in the kbd-entry.
          (if (char-lower-case? (command-char event))
              (begin
                ;; Change the character to uppercase.
                (slot-set! event 'command-char (char-upcase (command-char event)))
                ;; Get rid of the shift.
                (slot-set! event 'modifier-keys (delq 'shift (modifier-keys event)))))))
  (let ((mod-keys (modifier-keys event)))
    ;; Put them in alphabetical order: ACHMsS.
    (slot-set! event 'modifier-keys
               (intersect-order mod-keys
                                '(alt control hyper meta super shift))))
  event)

;; Now we convert the [[<key-event>]] back to a [[kbd-entry]].
(define-method (event->kbd (event <key-event>))
  (let ((mods (next-method))
        (cmd-char (command-char->string (command-char event))))
    (format #f "~a~a" mods cmd-char)))

(define-method (event->kbd (event <modifier-key-event>))
  (let ((mods (map string (map modifier-symbol->char (modifier-keys event)))))
    (string-join `(,@mods "") "-")))

;; Instead of using [[define-generic]] I've written a convenience macro
;; [[define-generic-public]] that exports the symbol to the current
;; module.  This mimics the functionality of [[define-public]].  In
;; general, any *-public macro will export the symbol or syntax to the
(define (modifier-symbol->char sym)
    (case sym
      ((alt) #\A)
      ((control) #\C)
      ((hyper) #\H)
      ((meta) #\M)
      ((super) #\s)
      ((shift) #\S)
      (else (error "Bad modifier symbol " sym))))

(define (command-char->string c)
    (case c
      ((#\cr #\newline) "RET")
      ((#\del) "DEL")
      ((#\esc) "ESC")
      ((#\tab) "TAB")
      ((#\space) "SPC")
      (else (string c))))

(define-method (write (obj <key-event>) port)
  (display "#<key-event " port)
  (display (event->kbd obj) port)
  (display ">" port))

(define (event? obj)
  (is-a? obj <event>))

(define (key-event? obj)
  (is-a? obj <key-event>))

(define-method (canonize-event! (event <mouse-event>))
  (let ((mod-keys (modifier-keys event)))
    ;; Put them in alphabetical order: ACHMsS.
    (slot-set! event 'modifier-keys
               (intersect-order mod-keys
                                '(alt control hyper meta super shift)))
    event))

;; The @var{kbd-entry} for mouse events is similar to key events.  The
;; regular expression is
;; @code{^(([ACHMsS]-)*)((up-|down-|drag-)?mouse-([123]))\$}.
(define-kbd-converter (kbd-entry->mouse-event kbd-entry)
  (let* ((regex "^(([ACHMsS]-)*)((up-|down-|drag-)?mouse-([123]))$")
         (match (string-match regex kbd-entry)))
      (if match
          (let* ((symbol (string->symbol (match:substring match 3)))
                 (modifier-keys (get-modifier-keys (match:substring match 1))))
            ;; Warning that symbol is not used; squelch with this noop ref.
            symbol
            ;;; <event:Make and return mouse event.>=
            (make <mouse-event> #:position #f
                  #:button (string->number (match:substring match 5))
                  #:state (let ((state-string (match:substring match 4)))
                            (if state-string
                                (string->symbol
                                 (string-trim-right state-string #\-))
                                'click))
                  #:modifier-keys modifier-keys))
          ;; It doesn't specify a mouse event; return false.
          #f)))

(define-method (event->kbd (event <mouse-event>))
  (define (state->list state)
    (case state
      ((up down drag)
       (list (symbol->string state)))
      ((click)
       '())
      (else
       (error "Bad state state for mouse event " state))))
  (let ((mods (map string (map modifier-symbol->char (modifier-keys event))))
        (state-list (state->list (state event))))
    (string-join
     `(,@mods ,@state-list "mouse" ,(number->string (button event)))
     "-")))

(define* (mouse-event? obj #:optional (of-state #f))
  (and (is-a? obj <mouse-event>)
       (if of-state
           (eq? of-state (state obj))
           #t)))

(define (up-mouse-event? e)
  (mouse-event? e 'up))

(define (down-mouse-event? e)
  (mouse-event? e 'down))

(define (drag-mouse-event? e)
  (mouse-event? e 'drag))

(define (click-mouse-event? e)
  (mouse-event? e 'click))

(define (motion-mouse-event? e)
  (mouse-event? e 'motion))

(define-method (canonize-event! (event <event>))
  event)

(define-method (event->kbd (event <event>))
  #f)

;;; Now we can register it.
(register-kbd-converter 'kbd-entry->key-event kbd-entry->key-event)
