;;; Emacsy --- An embeddable Emacs-like library using GNU Guile
;;;
;;; Copyright (C) 2012, 2013 Shane Celis <shane.celis@gmail.com>
;;; Copyright (C) 2019 Jan (janneke) Nieuwenhuizen <janneke@gnu.org>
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

(define-module (emacsy text)
  #:use-module (ice-9 optargs)
  #:use-module (ice-9 gap-buffer)
  #:use-module (ice-9 regex)
  #:use-module (oop goops)
  #:use-module (emacsy util)
  #:use-module (emacsy mru-stack)
  #:use-module (emacsy self-doc)
  #:use-module (emacsy event)
  #:use-module (emacsy keymap)
  #:use-module (emacsy command)
  #:use-module (emacsy klecl)
  #:use-module (emacsy mode)
  #:use-module (emacsy buffer)
  #:export (buffer-string
            buffer-substring
            point
            point-min
            point-max
            mark
            set-mark
            char-after
            char-before
            backward-line
            current-column
            line-length
            line-number-at-pos
            insert-char
            delete-line
            delete-word
            buffer:re-search-forward
            buffer:re-search-backward
            buffer:line-length
            buffer:current-column
            buffer:beginning-of-line
            buffer:end-of-line
            buffer:set-mark
            buffer:mark
            <text-buffer>
            gap-buffer
            buffer:string
            buffer:substring
            buffer:goto-char
            buffer:point
            buffer:point-min
            buffer:point-max
            ;;buffer:set-mark
            ;;buffer:mark
            buffer:char-before
            buffer:char-after
            buffer:insert-string
            buffer:insert-char
            buffer:delete-char
            buffer:delete-region))

;;; Commentary:

;;@section emacsy text

;;Editing and stuff.

;;; Code:

;;Our minibuffer and messages buffer require a text buffer.  We try to
;;stay very close to the Emacs interface with respect to naming,
;;optional parameters and interactiveness.

(define (buffer-string)
  "Return the contents of the current buffer as a string."
  ((compose buffer:string current-buffer)))

(define (buffer-substring start end)
  "Return the contents of part of the current buffer as a string.
The two arguments START and END are character positions;
they can be in either order."
  (buffer:substring (current-buffer) start end))

(define (point)
  ((compose buffer:point current-buffer)))

(define (point-min)
  ((compose buffer:point-min current-buffer)))

(define-interactive (beginning-of-buffer #:optional arg)
  "Move point to the beginning of the buffer."
  (goto-char (point-min)))

(define (point-max)
  "Return the maximum permissible value of point in the current buffer."
  ((compose buffer:point-max current-buffer)))

(define-interactive (end-of-buffer #:optional arg)
  "Move point to the end of the buffer."
  (goto-char (point-max)))

(define* (mark #:optional force)
  "Return this buffer’s mark value as integer, or #F if never set."
  (buffer:mark (current-buffer)))

(define (set-mark pos)
  "Set this buffer’s mark to POS."
  (buffer:set-mark (current-buffer) pos))

(define-interactive (set-mark-command #:optional arg)
  "Set the mark where point is, and activate it; or jump to the mark."
  (if arg (goto-char (mark))
      (set-mark (point))))

(define-interactive (mark-whole-buffer)
  "Put point at beginning and mark at end of buffer."
  (goto-char (point-min))
  (set-mark (point))
  (goto-char (point-max)))

(define-interactive (exchange-point-and-mark)
  "Put the mark where point is now, and point where the mark is now."
  (let ((m (mark)))
    (set-mark (point))
    (goto-char m)))

(define* (char-after #:optional (point (point)))
  "Return character in current buffer at position POS."
  (buffer:char-after (current-buffer) point))

(define* (char-before #:optional (point (point)))
  "Return character in current buffer preceding position POS."
  (buffer:char-before (current-buffer) point))

(define-interactive (goto-char #:optional (pos (point)))
  "Set point to POS, a number.
Beginning of buffer is (point-min), end is (point-max).

The return value is POS."
  (buffer:goto-char (current-buffer) pos))

(define-interactive (forward-char #:optional (n 1))
  "Move point N characters forward (backward if N is negative)."
  (buffer:goto-char (current-buffer) (+ (point) n)))

(define-interactive (backward-char #:optional (n 1))
  "Move point N characters backward (forward if N is negative)."
  (forward-char (- n)))

(define-interactive (beginning-of-line #:optional (n 1))
  "Move point to beginning of current line (in the logical order).
With argument N not #F or 1, move forward N - 1 lines first.
If point reaches the beginning or end of buffer, it stops there."
  (buffer:beginning-of-line (current-buffer) n))

(define-interactive (end-of-line #:optional (n 1))
  "Move point to end of current line (in the logical order).
With argument N not #F or 1, move forward N - 1 lines first.
If point reaches the beginning or end of buffer, it stops there."
  (buffer:end-of-line (current-buffer) n))

(define-interactive (move-beginning-of-line #:optional (n 1))
  "Move point to beginning of current line as displayed.
With argument N not #F or 1, move forward N - 1 lines first.
If point reaches the beginning or end of buffer, it stops there.
(But if the buffer doesn’t end in a newline, it stops at the
beginning of the last line.)"
  (beginning-of-line n))

(define-interactive (move-end-of-line #:optional (n 1))
  "Move point to end of current line as displayed.
With argument N not #F or 1, move forward N - 1 lines first.
If point reaches the beginning or end of buffer, it stops there."
  (end-of-line n))

(define-interactive (re-search-forward regexp #:optional (bound #f) (no-error? #f) (repeat 1))
  "Search forward from point for regular expression REGEXP.
Set point to the end of the occurrence found, and return point."
  (buffer:re-search-forward (current-buffer) regexp bound no-error? repeat))

(define-interactive (re-search-backward regexp #:optional (bound #f) (no-error? #f) (repeat 1))
  "Search backward from point for regular expression REGEXP."
  (buffer:re-search-backward (current-buffer) regexp bound no-error? repeat))

(define forward-word-regexp (make-regexp "\\s*\\w+\\b"))
(define-interactive (forward-word #:optional (n 1))
  "Move point forward N words (backward if N is negative).
If N is omitted or #F, move point forward one word."
  (if (< n 0) (backward-word (- n))
      (re-search-forward forward-word-regexp #f #t n)))

(define backward-word-regexp (make-regexp "\\b\\w+\\s*"))
(define-interactive (backward-word #:optional (n 1))
  "Move backward until encountering the beginning of a word.
With argument N, do this that many times.
If Nis omitted or #F, move point backward one word."
  (if (< n 0) (forward-word (- n))
      (re-search-backward backward-word-regexp #f #t n)))

(define %target-column #f)
(define-interactive (forward-line #:optional (n 1))
  "Move N lines forward (backward if N is negative).
Precisely, if point is on line I, move to the start of line I + N
If there isn’t room, go as far as possible (no error)."
  (unless (zero? n)
    (if (< n 0) (backward-line (- n))
        (let* ((column (current-column))
               (len (line-length))
               (pos (+ (point) (- len column))))
          (when (eq? pos (1- (point-max)))
            (set! pos (1+ pos)))
          (unless (and %target-column
                       (or (eq? last-command this-command)
                           (eq? last-command 'previous-line-trampoline)
                           (eq? last-command 'next-line-trampoline)))
            (set! %target-column column))
          (if (>= pos (point-max)) (goto-char (point-max))
              (begin
                (goto-char pos)
                (let ((len (line-length)))
                  (goto-char (+ (point) (min (1- len) %target-column))))
                (when (and (< (min (1- len) %target-column))
                           (eq? (point) (1- (point-max)))
                           (eq? 0 (and=> (char-after (1+ (point))) char->integer)))
                  (goto-char (point-max)))
                (forward-line (1- n))))))))

(define* (backward-line #:optional (n 1))
  "Move N lines backward (forward if N is negative).
Precisely, if point is on line I, move to the start of line I + N
If there isn’t room, go as far as possible (no error)."
  (unless (zero? n)
    (if (< n 0) (forward-line (- n))
        (let* ((column (current-column))
               (pos (- (point) column 1)))
          (unless (and %target-column
                       (or (eq? last-command this-command)
                           (eq? last-command 'previous-line-trampoline)
                           (eq? last-command 'next-line-trampoline)))
            (set! %target-column column))
          (if (< pos 1) (goto-char 0)
              (begin
                (goto-char pos)
                (let ((len (line-length)))
                  (goto-char (- (point) (min (1- len) (current-column))))
                  (goto-char (+ (point) (min (1- len) %target-column)))
                  (backward-line (1- n)))))))))

(define (current-column)
  "Return the horizontal position of point.  Beginning of line is column 0."
  (buffer:current-column (current-buffer)))

(define* (line-number-at-pos #:optional (pos (point)))
  (buffer:line-number-at-pos (current-buffer) pos))

(define (line-length)
  "Return the length of the current line."
  (buffer:line-length (current-buffer)))

(define-interactive (next-line #:optional (n 1))
  "Move cursor vertically down N lines."
  (forward-line n))

(define-interactive (previous-line #:optional (n 1))
  "Move cursor vertically up N lines."
  (backward-line n))

(define-interactive (goto-line line)
  "Go to LINE, counting from line 1 at beginning of buffer."
  (goto-char (point-min))
  (forward-line (1- line)))

(define-interactive (insert-char character #:optional (count 1))
  "Insert COUNT copies of CHARACTER."
  (buffer:insert-string (current-buffer) (make-string count character)))

(define-interactive (insert #:rest args)
  "Insert the arguments, either strings or characters, at point.
Point and after-insertion markers move forward to end up after the
inserted text."
  (and (current-buffer)
       (if (null? args) 0
           (let ((arg (car args)))
             (run-hook before-buffer-change-hook (current-buffer))
             (cond
              ((string? arg)
               (buffer:insert-string (current-buffer) arg))
              ((char? arg)
               (buffer:insert-char (current-buffer) arg))
              (else #f))
             (set! (buffer-modified? (current-buffer)) #t)
             (incr! (buffer-modified-tick (current-buffer)))
             (run-hook after-buffer-change-hook (current-buffer))))))

(define-interactive (self-insert-command #:optional (n 1))
  "Insert the character you type."
  (and (>= n 1)
       (insert (command-char this-command-event) n)))

(define-variable kill-ring '("")
  "List of killed text sequences.")

(define (kill-command? command)
  (memq command '(kill-region-trampoline kill-line-trampoline kill-word-trampoline)))

(define-interactive (append-next-kill #:optional interactive?)
  "Cause following command, if it kills, to add to previous kill."
  #t)

(define (append-kill?)
  (memq last-command '(append-next-kill-trampoline kill-region-trampoline kill-line-trampoline kill-word-trampoline)))

(define (add-kill! text)
  (set! kill-ring
        (if (append-kill?) (cons (string-append (car kill-ring) text) (cdr kill-ring))
            (cons text kill-ring))))

(define-interactive (yank)
  "Reinsert (paste) the last stretch of killed text."
  (when (pair? kill-ring)
    (insert (car kill-ring))))

(define-interactive (yank-pop)
  "Replace just-yanked stretch of killed text with a different stretch."
  (cond ((or (eq? last-command this-command)
             (eq? last-command 'yank-trampoline))
         (let ((len (string-length (car kill-ring))))
           (goto-char (- (point) len))
           (delete-region (point) (+ (point) len))
           (set! kill-ring (append (cdr kill-ring) (list-tail kill-ring 1)))
           (yank)))
        (else (message "Previous command was not a yank"))))

(define-interactive (delete-char #:optional (n 1) kill?)
  "Delete the following N characters (previous if N is negative).
If the optional second argument KILL? is used and not #F, kill
instead (save in kill ring)."
  (let ((beg (point)))
    (forward-char n)
    ((if kill? kill-region delete-region) beg (point))))

(define-interactive (delete-forward-char #:optional (n 1))
  "Delete the following N characters (previous if N is negative)."
  (buffer:delete-char (current-buffer) n))

(define-interactive (forward-delete-char #:optional (n 1))
  "Alias for delete-forward-char."
  (buffer:delete-char (current-buffer) n))

(define-interactive (delete-backward-char #:optional (n 1))
  "Delete the previous N characters (following if N is negative)."
  (buffer:delete-char (current-buffer) (- n)))

(define-interactive (backward-delete-char #:optional (n 1))
  "Alias for delete-backward-char."
  (delete-backward-char n))

(define-interactive (delete-region #:optional (start (point)) (end (mark)))
  "Delete the text between START and END.
If called interactively, delete the region between point and mark.
This command deletes buffer text without modifying the kill ring."
  (let ((text (buffer:delete-region (current-buffer) start end)))
    (when text
      (set! (buffer-modified? (current-buffer)) #t)
      (incr! (buffer-modified-tick (current-buffer))))
    text))

(define-interactive (erase-buffer)
  "Delete the entire contents of the current buffer."
  (delete-region (point-min) (point-max)))

(define-interactive (kill-region #:optional (start (point)) (end (mark)))
  "Kill (cut) text between point and mark.
This deletes the text from the buffer and saves it in the kill ring.
The command C-y can retrieve it from there.
(If you want to save the region without killing it, use M-w.)"
  (add-kill!
   (delete-region (if (> end start) start end) (if (> end start) end start))))

(define-interactive (kill-ring-save #:optional (start (point)) (end (mark)))
  "Save the region as if killed, but don’t kill it."
  (add-kill!
   (buffer-substring (if (> end start) start end) (if (> end start) end start))))

(define (delete-line n)
  (let ((beg (point))
        (column (current-column))
        (len (line-length)))
    (forward-line n)
    (unless (or (and (zero? column)
                     (= len 1))
                (eq? (point) (point-max)))
      (goto-char (- (point) (current-column) 1)))
    (delete-region beg (point))))

(define-interactive (kill-line #:optional (n 1))
  "Kill the rest of the current line; if no nonblanks there, kill thru newline.
With prefix argument N, kill that many lines from point.
Negative arguments kill lines backward.
With zero argument, kills the text before point on the current line.

To kill a whole line, when point is not at the beginning, type C-a C-k C-k."
  (add-kill! (delete-line n)))

(define (delete-word n)
  (let ((beg (point)))
    (forward-word n)
    (delete-region beg (point))))

(define-interactive (kill-word #:optional (n 1))
  "Kill characters forward until encountering the end of a word.
With argument N, do this that many times."
  (add-kill! (delete-word n)))

(define-interactive (backward-kill-word #:optional (n 1))
  "Kill characters backward until encountering the beginning of a word.
With argument N, do this that many times."
  (kill-word (- n)))

;; @subsection Optional text buffer interface
;;
;; A child of <buffer>, such as <text-buffer>, <minibuffer> or a custom UI buffer
;; may override these, for efficiency or otherwise.

(define-method (buffer:substring (buffer <buffer>) start end)
  (let ((s (if (> end start) start end))
        (e (if (> end start) end start)))
    (substring (buffer-string) (1- s) (1- e))))

(define-method (buffer:re-search-forward (buffer <buffer>) regexp bound no-error? repeat)
  (if (= repeat 0) (buffer:point buffer)
      (let* ((string (buffer:string buffer))
             (pt (buffer:point buffer))
             (m (regexp-exec regexp string (1- pt))))
        (cond (m (buffer:goto-char buffer (1+ (match:end m 0)))
                 (buffer:re-search-forward buffer regexp bound no-error? (1- repeat)))
              (no-error? #f)
              (else (scm-error 'no-match 're-search-forward
                               "No match found for regexp '~a' in ~s after point ~a"
                               (list regexp string pt) #f))))))

(define-method (buffer:re-search-backward (buffer <buffer>) regexp bound no-error? repeat)
  (if (= repeat 0) (buffer:point buffer)
      (let loop ((start-search 0) (last-match-start #f))
        (let* ((string (buffer:string buffer))
               (pt (buffer:point buffer))
               (m (regexp-exec regexp string start-search)))
          (cond ((and m (< (match:start m 0) (1- pt)))
                 (loop (match:end m 0) (match:start m 0)))
                (last-match-start
                 (buffer:goto-char buffer (1+ last-match-start))
                 (buffer:re-search-backward buffer regexp bound no-error? (1- repeat)))
                (no-error? #f)
                (else (scm-error
                       'no-match 're-search-backward
                       "No match found for regexp '~a' in ~s before point ~a"
                       (list regexp string pt) #f)))))))


(define newline-regexp (make-regexp "\\\n"))

(define-method (buffer:line-length (buffer <buffer>))
  (let ((start (1+ (or (save-excursion (re-search-backward newline-regexp #f #t)) 0)))
        (end (or (save-excursion (re-search-forward newline-regexp #f #t)) (point-max))))
    (- end start)))

(define-method (buffer:current-column (buffer <buffer>))
  (let ((start (1+ (or (save-excursion (re-search-backward newline-regexp #f #t)) 0))))
    (- (point) start)))

(define-method (buffer:line-number-at-pos (buffer <buffer>) pos)
  (length (string-split (buffer-substring (point-min) pos) #\newline)))

(define-method (buffer:beginning-of-line (buffer <buffer>) n)
  (goto-char (- (point) (current-column))))

(define-method (buffer:end-of-line (buffer <buffer>) n)
  (goto-char (+ (point) (- (line-length) (current-column) 1)))
  (when (and (eq? (point) (1- (point-max)))
             (eq? 0 (and=> (char-after (1+ (point))) char->integer)))
    (goto-char (point-max))))

(define-method (buffer:set-mark (buffer <buffer>) pos)
  (message "buffer:set-mark not implemented" buffer))

(define-method (buffer:mark (buffer <buffer>))
  (message "buffer:mark not implemented" buffer))

;; @subsection Editing for Gap Buffer

(define (gb-char-before gb point)
  (and (> point (gb-point-min gb))
       (string-ref (gb->string gb) (- point 2))))

(define (gb-char-after gb point)
  (and (< point (gb-point-max gb))
       (string-ref (gb->string gb) (1- point))))

;; @var{<text-buffer>} inherits from buffer and implements the simplest
;; text editing for the Gap Buffer.
(define-class <text-buffer> (<buffer>)
  ;;define-class <text-buffer> (<buffer>)
  (gap-buffer #:accessor gap-buffer #:init-form (make-gap-buffer "")))

(define-method (buffer:string (buffer <text-buffer>))
  (gb->string (gap-buffer buffer)))

(define-method (buffer:goto-char (buffer <text-buffer>) pos)
  (gb-goto-char (gap-buffer buffer) pos))

(define-method (buffer:point (buffer <text-buffer>))
  (gb-point (gap-buffer buffer)))

(define-method (buffer:point-min (buffer <text-buffer>))
  (gb-point-min (gap-buffer buffer)))

(define-method (buffer:point-max (buffer <text-buffer>))
  (gb-point-max (gap-buffer buffer)))

(define-method (buffer:set-mark (buffer <text-buffer>) pos)
  (message "buffer:set-mark not implemented"))

(define-method (buffer:mark (buffer <text-buffer>))
  (message "buffer:mark not implemented"))

(define-method (buffer:char-before (buffer <text-buffer>) point)
  (gb-char-before (gap-buffer buffer) point))

(define-method (buffer:char-after (buffer <text-buffer>) pos)
  (gb-char-after (gap-buffer buffer) pos))

(define-method (buffer:insert-string (buffer <text-buffer>) string)
  (gb-insert-string! (gap-buffer buffer) string))

(define-method (buffer:insert-char (buffer <text-buffer>) char)
  (gb-insert-char! (gap-buffer buffer) char))

(define-method (buffer:delete-char (buffer <text-buffer>) n)
  (gb-delete-char! (gap-buffer buffer) n))

(define-method (buffer:delete-region (buffer <text-buffer>) start end)
  (let* ((point (buffer:point buffer))
         (gb (gap-buffer buffer))
         (s (if (< start end) start end))
         (e (if (< start end) end start)))
    (goto-char s)
    (let ((text (substring (buffer:string buffer) (1- s) (1- e)))
          (point (cond ((> point e) (- point e s))
                       ((> point s) s)
                       (else point))))
      (gb-delete-char! (gap-buffer buffer) (- e s))
      (goto-char point)
      text)))
