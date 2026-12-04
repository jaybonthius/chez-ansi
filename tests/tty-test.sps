(import (chezscheme) (test) (ansi) (only (process) open-pty pty-name pty-resize! pty-close!))

(define c-pipe (begin (load-shared-object #f) (foreign-procedure "pipe" (u8*) int)))
(define c-close (foreign-procedure "close" (int) int))

(define (call-with-pipe proc)
  (let ([fds (make-bytevector 8 0)])
    (assert (= 0 (c-pipe fds)))
    (let ([read-end (bytevector-s32-native-ref fds 0)] [write-end (bytevector-s32-native-ref fds 4)])
      (dynamic-wind
        void
        (lambda () (proc write-end))
        (lambda () (c-close read-end) (c-close write-end))))))

(define (call-with-terminal rows columns proc)
  (let* ([pty (open-pty rows columns)]
         [port (open-file-input/output-port (pty-name pty) (file-options no-create no-truncate) (buffer-mode none))])
    (dynamic-wind
      void
      (lambda () (proc pty (port-file-descriptor port)))
      (lambda () (close-port port) (pty-close! pty)))))

(define (variables . pairs)
  (lambda (name)
    (let loop ([pairs pairs])
      (cond
        [(null? pairs) #f]
        [(string=? name (car pairs)) (cadr pairs)]
        [else (loop (cddr pairs))]))))

(define (detected fd . pairs)
  (let ([c (detect-capabilities fd (apply variables pairs))])
    (list (capabilities-color c) (capabilities-interactive? c) (capabilities-unicode? c))))

(test "a terminal is a tty with its window's size, read again after a resize"
  (call-with-terminal 33 91
    (lambda (pty fd)
      (check (tty? fd))
      (check-equal? '(33 91) (call-with-values (lambda () (tty-size fd)) list))
      (check-equal? 91 (terminal-width fd (variables "COLUMNS" "100")))
      (pty-resize! pty 40 120)
      (check-equal? '(40 120) (call-with-values (lambda () (tty-size fd)) list))
      (check-equal? 120 (terminal-width fd (variables)))
      (pty-resize! pty 0 50)
      (check-equal? '(#f 50) (call-with-values (lambda () (tty-size fd)) list))
      (check-equal? 50 (terminal-width fd (variables)))
      (pty-resize! pty 0 0)
      (check-equal? '(#f #f) (call-with-values (lambda () (tty-size fd)) list))
      (check-equal? 100 (terminal-width fd (variables "COLUMNS" "100"))))))

(test "a pipe is no tty and has no size; the width falls back to COLUMNS, then 80"
  (call-with-pipe
    (lambda (fd)
      (check (not (tty? fd)))
      (check-equal? '(#f #f) (call-with-values (lambda () (tty-size fd)) list))
      (check-equal? 100 (terminal-width fd (variables "COLUMNS" "100")))
      (check-equal? 80 (terminal-width fd (variables "COLUMNS" "wide")))
      (check-equal? 80 (terminal-width fd (variables "COLUMNS" "0")))
      (check-equal? 80 (terminal-width fd (variables))))))

(test "a terminal is interactive unless TERM is dumb or unknown; a pipe never is"
  (call-with-terminal 24 80
    (lambda (pty fd)
      (check-equal? '(ansi16 #t #f) (detected fd "TERM" "xterm"))
      (check-equal? '(ansi16 #t #f) (detected fd))
      (check-equal? '(none #f #f) (detected fd "TERM" "dumb"))
      (check-equal? '(none #f #f) (detected fd "TERM" "unknown"))))
  (call-with-pipe
    (lambda (fd)
      (check-equal? '(none #f #f) (detected fd "TERM" "xterm-256color")))))

(test "colour depth comes from COLORTERM, then TERM"
  (call-with-terminal 24 80
    (lambda (pty fd)
      (check-equal? 'truecolor (car (detected fd "TERM" "xterm-256color" "COLORTERM" "truecolor")))
      (check-equal? 'truecolor (car (detected fd "TERM" "xterm" "COLORTERM" "24bit")))
      (check-equal? 'ansi256 (car (detected fd "TERM" "tmux-256color")))
      (check-equal? 'ansi16 (car (detected fd "TERM" "xterm" "COLORTERM" "yes"))))))

(test "NO_COLOR and CLICOLOR=0 turn colour off; NO_COLOR beats every force"
  (call-with-terminal 24 80
    (lambda (pty fd)
      (check-equal? '(none #t #f) (detected fd "TERM" "xterm" "NO_COLOR" "1"))
      (check-equal? '(ansi16 #t #f) (detected fd "TERM" "xterm" "NO_COLOR" ""))
      (check-equal? '(none #t #f) (detected fd "TERM" "xterm" "CLICOLOR" "0"))
      (check-equal? '(ansi16 #t #f) (detected fd "TERM" "xterm" "CLICOLOR" "0" "CLICOLOR_FORCE" "1"))
      (check-equal? '(none #t #f) (detected fd "TERM" "xterm" "NO_COLOR" "1" "FORCE_COLOR" "1"))))
  (call-with-pipe
    (lambda (fd)
      (check-equal? '(ansi16 #f #f) (detected fd "CLICOLOR_FORCE" "1"))
      (check-equal? '(none #f #f) (detected fd "CLICOLOR_FORCE" "0"))
      (check-equal? '(ansi256 #f #f) (detected fd "FORCE_COLOR" "1" "TERM" "xterm-256color"))
      (check-equal? '(none #f #f) (detected fd "FORCE_COLOR" "1" "NO_COLOR" "1")))))

(test "Unicode when the first locale variable set names UTF-8 and TERM is not linux"
  (call-with-pipe
    (lambda (fd)
      (check (caddr (detected fd "LANG" "en_US.UTF-8")))
      (check (caddr (detected fd "LC_CTYPE" "C.utf8")))
      (check (not (caddr (detected fd "LC_ALL" "C" "LANG" "en_US.UTF-8"))))
      (check (caddr (detected fd "LC_ALL" "" "LANG" "en_US.UTF-8")))
      (check (not (caddr (detected fd "LANG" "en_US.UTF-8" "TERM" "linux"))))
      (check (not (caddr (detected fd)))))))

(test "detection reads the process environment by default"
  (call-with-pipe
    (lambda (fd)
      (check (capabilities? (detect-capabilities fd)))
      (check (fixnum? (terminal-width fd))))))
