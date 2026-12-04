(library (ansi)
  (export
    ;; What a stream supports
    color-depth color-depths terminal-feature terminal-features
    make-capabilities capabilities? capabilities-color
    capabilities-interactive? capabilities-unicode?
    detect-capabilities terminal-width tty? tty-size

    ;; Styles
    color-name color-names make-rgb rgb? text-attribute text-attributes
    make-style style? paint
    hyperlink window-title

    ;; Control sequences
    cursor-up erase-line erase-below carriage-return

    ;; Measuring
    visible-width truncate-to-width strip-sequences)
  (import (chezscheme))

  (define-enumeration color-depth (none ansi16 ansi256 truecolor) color-depths)
  (define-enumeration terminal-feature (interactive unicode) terminal-features)

  (define-enumeration color-name
    (black red green yellow blue magenta cyan white
     bright-black bright-red bright-green bright-yellow
     bright-blue bright-magenta bright-cyan bright-white)
    color-names)

  (define-enumeration text-attribute (bold dim italic underline inverse strikethrough)
    text-attributes)

  (define (enum-set-within? x universe)
    (and (enum-set? x) (enum-set-subset? x universe)))

  (define-record-type capabilities
    (nongenerative) (sealed #t)
    (fields color features)
    (protocol
      (lambda (new)
        (lambda (color features)
          (unless (enum-set-member? color (color-depths none ansi16 ansi256 truecolor))
            (assertion-violation 'make-capabilities "not a color depth" color))
          (unless (enum-set-within? features (terminal-features interactive unicode))
            (assertion-violation 'make-capabilities "not a set of terminal features" features))
          (new color features)))))

  (define (check-capabilities who caps)
    (unless (capabilities? caps) (assertion-violation who "not capabilities" caps)))

  (define (capabilities-interactive? caps)
    (check-capabilities 'capabilities-interactive? caps)
    (enum-set-member? 'interactive (capabilities-features caps)))

  (define (capabilities-unicode? caps)
    (check-capabilities 'capabilities-unicode? caps)
    (enum-set-member? 'unicode (capabilities-features caps)))

  (define (check-descriptor who fd)
    (unless (and (fixnum? fd) (fx>= fd 0)) (assertion-violation who "not a file descriptor" fd)))

  (define c-isatty
    (begin
      (load-shared-object #f)
      (foreign-procedure "isatty" (int) int)))

  (define (string-suffix? suffix s)
    (let ([n (string-length s)] [k (string-length suffix)])
      (and (fx<= k n) (string=? suffix (substring s (fx- n k) n)))))

  (define (string-contains? s part)
    (let ([n (string-length s)] [k (string-length part)])
      (let loop ([i 0])
        (and (fx<= (fx+ i k) n)
             (or (string=? part (substring s i (fx+ i k)))
                 (loop (fx+ i 1)))))))

  ;; TIOCGWINSZ is fixed by each system's ABI; Chez offers no portable call
  ;; for a descriptor's window size.
  (define tiocgwinsz
    (let ([machine (symbol->string (machine-type))])
      (cond
        [(exists (lambda (system) (string-suffix? system machine)) '("osx" "fb" "ob" "nb")) #x40087468]
        [(string-suffix? "le" machine) (if (string-contains? machine "ppc") #x40087468 #x5413)]
        [else #f])))

  (define c-ioctl-winsize
    (and tiocgwinsz (foreign-procedure (__varargs_after 2) "ioctl" (int unsigned-long u8*) int)))

  (define (tty? fd)
    (check-descriptor 'tty? fd)
    (fx= 1 (c-isatty fd)))

  (define (tty-size fd)
    (check-descriptor 'tty-size fd)
    (let ([winsize (make-bytevector 8 0)])
      (if (and c-ioctl-winsize (fx= 0 (c-ioctl-winsize fd tiocgwinsz winsize)))
          (let ([rows (bytevector-u16-native-ref winsize 0)]
                [columns (bytevector-u16-native-ref winsize 2)])
            (values (and (fx> rows 0) rows) (and (fx> columns 0) columns)))
          (values #f #f))))

  (define (check-lookup who lookup)
    (unless (procedure? lookup) (assertion-violation who "not a procedure" lookup)))

  (define (environment-value lookup name)
    (let ([value (lookup name)])
      (and (string? value) (not (string=? value "")) value)))

  (define (utf-8-locale? locale)
    (and locale
         (let ([locale (string-downcase locale)])
           (or (string-contains? locale "utf-8") (string-contains? locale "utf8")))))

  (define detect-capabilities
    (case-lambda
      [(fd) (detect-capabilities fd getenv)]
      [(fd lookup)
       (check-descriptor 'detect-capabilities fd)
       (check-lookup 'detect-capabilities lookup)
       (let* ([value (lambda (name) (environment-value lookup name))]
              [term (value "TERM")]
              [interactive? (and (tty? fd) (not (member term '("dumb" "unknown"))))]
              [forced? (or (value "FORCE_COLOR")
                           (let ([force (value "CLICOLOR_FORCE")]) (and force (not (string=? force "0")))))]
              [no-color? (or (value "NO_COLOR")
                             (and (equal? (value "CLICOLOR") "0") (not forced?)))]
              [color (cond
                       [no-color? 'none]
                       [(not (or interactive? forced?)) 'none]
                       [(member (value "COLORTERM") '("truecolor" "24bit")) 'truecolor]
                       [(and term (string-contains? term "256color")) 'ansi256]
                       [else 'ansi16])]
              [unicode? (and (utf-8-locale? (or (value "LC_ALL") (value "LC_CTYPE") (value "LANG")))
                             (not (equal? term "linux")))])
         (make-capabilities color
           ((enum-set-constructor (terminal-features))
            (append (if interactive? '(interactive) '()) (if unicode? '(unicode) '())))))]))

  (define terminal-width
    (case-lambda
      [(fd) (terminal-width fd getenv)]
      [(fd lookup)
       (check-descriptor 'terminal-width fd)
       (check-lookup 'terminal-width lookup)
       (let-values ([(rows columns) (tty-size fd)])
         (or columns
             (let ([n (let ([text (environment-value lookup "COLUMNS")]) (and text (string->number text)))])
               (and (fixnum? n) (fx> n 0) n))
             80))]))

  (define-record-type rgb
    (nongenerative) (sealed #t)
    (fields red green blue)
    (protocol
      (lambda (new)
        (lambda (red green blue)
          (for-each
            (lambda (c)
              (unless (and (fixnum? c) (fx<= 0 c 255))
                (assertion-violation 'make-rgb "not a component from 0 to 255" c)))
            (list red green blue))
          (new red green blue)))))

  (define color-name-list (enum-set->list (enum-set-universe (color-names))))

  (define (color? x)
    (or (and (symbol? x) (memq x color-name-list) #t)
        (and (fixnum? x) (fx<= 0 x 255))
        (rgb? x)))

  (define-record-type style
    (nongenerative) (sealed #t)
    (fields foreground background attributes)
    (protocol
      (lambda (new)
        (lambda (foreground background attributes)
          (unless (or (not foreground) (color? foreground))
            (assertion-violation 'make-style "not a color" foreground))
          (unless (or (not background) (color? background))
            (assertion-violation 'make-style "not a color" background))
          (unless (enum-set-within? attributes (enum-set-universe (text-attributes)))
            (assertion-violation 'make-style "not a set of text attributes" attributes))
          (new foreground background attributes)))))

  (define (color-name-index name)
    (let loop ([names color-name-list] [i 0])
      (if (eq? (car names) name) i (loop (cdr names) (fx+ i 1)))))

  (define xterm-16
    '#((0 0 0) (205 0 0) (0 205 0) (205 205 0) (0 0 238) (205 0 205) (0 205 205) (229 229 229)
       (127 127 127) (255 0 0) (0 255 0) (255 255 0) (92 92 255) (255 0 255) (0 255 255) (255 255 255)))

  (define cube-levels '#(0 95 135 175 215 255))

  (define (distance r g b rgb)
    (let ([dr (- r (car rgb))] [dg (- g (cadr rgb))] [db (- b (caddr rgb))])
      (+ (* dr dr) (* dg dg) (* db db))))

  (define (indexed->rgb n)
    (cond
      [(fx< n 16) (vector-ref xterm-16 n)]
      [(fx< n 232)
       (let ([i (fx- n 16)])
         (list (vector-ref cube-levels (fxquotient i 36))
               (vector-ref cube-levels (fxmodulo (fxquotient i 6) 6))
               (vector-ref cube-levels (fxmodulo i 6))))]
      [else (let ([v (fx+ 8 (fx* 10 (fx- n 232)))]) (list v v v))]))

  (define (nearest-16 r g b)
    (let loop ([i 1] [best 0] [best-distance (distance r g b (vector-ref xterm-16 0))])
      (if (fx= i 16)
          (list-ref color-name-list best)
          (let ([d (distance r g b (vector-ref xterm-16 i))])
            (if (< d best-distance) (loop (fx+ i 1) i d) (loop (fx+ i 1) best best-distance))))))

  ;; The cube and grey ramp choice is tmux's colour_find_rgb.
  (define (nearest-256 r g b)
    (define (cube-index v) (cond [(fx< v 48) 0] [(fx< v 115) 1] [else (fxquotient (fx- v 35) 40)]))
    (let* ([ir (cube-index r)] [ig (cube-index g)] [ib (cube-index b)]
           [cube (list (vector-ref cube-levels ir) (vector-ref cube-levels ig) (vector-ref cube-levels ib))]
           [cube-number (fx+ 16 (fx* 36 ir) (fx* 6 ig) ib)]
           [average (fxquotient (fx+ r g b) 3)]
           [grey-index (if (fx> average 238) 23 (fxmax 0 (fxquotient (fx- average 3) 10)))]
           [grey (let ([v (fx+ 8 (fx* 10 grey-index))]) (list v v v))])
      (if (< (distance r g b grey) (distance r g b cube))
          (fx+ 232 grey-index)
          cube-number)))

  (define (lower-color color depth)
    (cond
      [(symbol? color) color]
      [(fixnum? color)
       (cond
         [(not (eq? depth 'ansi16)) color]
         [(fx< color 16) (list-ref color-name-list color)]
         [else (apply nearest-16 (indexed->rgb color))])]
      [else
       (let ([r (rgb-red color)] [g (rgb-green color)] [b (rgb-blue color)])
         (case depth
           [(truecolor) color]
           [(ansi256) (nearest-256 r g b)]
           [else (nearest-16 r g b)]))]))

  (define (color-codes color depth background?)
    (let ([color (lower-color color depth)])
      (cond
        [(symbol? color)
         (let ([i (color-name-index color)])
           (list (fx+ (if (fx< i 8) 30 82) i (if background? 10 0))))]
        [(fixnum? color) (list (if background? 48 38) 5 color)]
        [else (list (if background? 48 38) 2 (rgb-red color) (rgb-green color) (rgb-blue color))])))

  (define (attribute-code attribute)
    (case attribute
      [(bold) 1]
      [(dim) 2]
      [(italic) 3]
      [(underline) 4]
      [(inverse) 7]
      [(strikethrough) 9]))

  (define (style-codes caps style)
    (let* ([depth (capabilities-color caps)]
           [styled? (or (capabilities-interactive? caps) (not (eq? depth 'none)))]
           [attributes (if styled? (map attribute-code (enum-set->list (style-attributes style))) '())])
      (if (eq? depth 'none)
          attributes
          (append attributes
            (if (style-foreground style) (color-codes (style-foreground style) depth #f) '())
            (if (style-background style) (color-codes (style-background style) depth #t) '())))))

  (define (paint caps style text)
    (check-capabilities 'paint caps)
    (unless (style? style) (assertion-violation 'paint "not a style" style))
    (unless (string? text) (assertion-violation 'paint "not a string" text))
    (let ([codes (style-codes caps style)])
      (if (null? codes)
          text
          (format "\x1b;[~{~a~^;~}m~a\x1b;[0m" codes text))))

  (define (hyperlink caps url text)
    (check-capabilities 'hyperlink caps)
    (unless (string? url) (assertion-violation 'hyperlink "not a string" url))
    (unless (string? text) (assertion-violation 'hyperlink "not a string" text))
    (if (capabilities-interactive? caps)
        (string-append "\x1b;]8;;" url "\x1b;\\" text "\x1b;]8;;\x1b;\\")
        text))

  (define (window-title caps title)
    (check-capabilities 'window-title caps)
    (unless (string? title) (assertion-violation 'window-title "not a string" title))
    (if (capabilities-interactive? caps)
        (string-append "\x1b;]2;" title "\x1b;\\")
        ""))

  (define (cursor-up n)
    (unless (and (fixnum? n) (fx>= n 0)) (assertion-violation 'cursor-up "not a count" n))
    (if (fx= n 0) "" (format "\x1b;[~dA" n)))

  (define erase-line (string->immutable-string "\x1b;[2K"))
  (define erase-below (string->immutable-string "\x1b;[J"))
  (define carriage-return (string->immutable-string "\r"))

  (include "ansi/width.scm")

  (define (bit-set? index n) (bitwise-bit-set? n index))

  (define (char-width c)
    (let ([n (char->integer c)])
      (cond
        [(fx< n 32) 0]
        [(fx< n 127) 1]
        [(fx< n 160) 0]
        ;; A terminal that clusters graphemes draws a character followed by
        ;; VS16 two columns wide; counting the selector itself keeps the sum
        ;; from falling short there, and only cuts early elsewhere.
        [(fx= n #xFE0F) 1]
        [(char-set:zero-width? n) 0]
        [(char-set:full-width? n) 2]
        ;; The table is built from Unicode 13; pictographs added since are
        ;; drawn two columns wide, and a width that undercounts makes a line
        ;; wrap.
        [(fx<= #x1F000 n #x1FAFF) 2]
        [else 1])))

  (define (escape-end text i n)
    (let ([j (fx+ i 1)])
      (cond
        [(fx= j n) j]
        [(char=? (string-ref text j) #\[)
         (let loop ([k (fx+ j 1)])
           (cond
             [(fx= k n) k]
             [(char<=? #\@ (string-ref text k) #\~) (fx+ k 1)]
             [else (loop (fx+ k 1))]))]
        [(char=? (string-ref text j) #\])
         (let loop ([k (fx+ j 1)])
           (cond
             [(fx= k n) k]
             [(char=? (string-ref text k) #\alarm) (fx+ k 1)]
             [(and (char=? (string-ref text k) #\esc) (fx< (fx+ k 1) n) (char=? (string-ref text (fx+ k 1)) #\\))
              (fx+ k 2)]
             [else (loop (fx+ k 1))]))]
        [else (fx+ j 1)])))

  (define (visible-width text)
    (unless (string? text) (assertion-violation 'visible-width "not a string" text))
    (let ([n (string-length text)])
      (let loop ([i 0] [width 0])
        (cond
          [(fx= i n) width]
          [(char=? (string-ref text i) #\esc) (loop (escape-end text i n) width)]
          [else (loop (fx+ i 1) (fx+ width (char-width (string-ref text i))))]))))

  (define (strip-sequences text)
    (unless (string? text) (assertion-violation 'strip-sequences "not a string" text))
    (let ([n (string-length text)])
      (let-values ([(out take) (open-string-output-port)])
        (let loop ([i 0] [start 0])
          (cond
            [(fx= i n)
             (put-string out text start (fx- n start))
             (take)]
            [(char=? (string-ref text i) #\esc)
             (put-string out text start (fx- i start))
             (let ([end (escape-end text i n)]) (loop end end))]
            [else (loop (fx+ i 1) start)])))))

  (define (sgr-open-after text start end open?)
    (if (and (fx>= (fx- end start) 3)
             (char=? (string-ref text (fx+ start 1)) #\[)
             (char=? (string-ref text (fx- end 1)) #\m))
        (not (member (substring text (fx+ start 2) (fx- end 1)) '("" "0")))
        open?))

  (define (link-open-after text start end open?)
    (if (and (fx>= (fx- end start) 4) (string=? "]8;" (substring text (fx+ start 1) (fx+ start 4))))
        (let ([body-end (if (char=? (string-ref text (fx- end 1)) #\alarm) (fx- end 1) (fx- end 2))])
          (let loop ([k (fx+ start 4)])
            (cond
              [(fx>= k body-end) open?]
              [(char=? (string-ref text k) #\;) (fx< (fx+ k 1) body-end)]
              [else (loop (fx+ k 1))])))
        open?))

  (define (truncate-to-width text width ellipsis)
    (define who 'truncate-to-width)
    (unless (string? text) (assertion-violation who "not a string" text))
    (unless (and (fixnum? width) (fx>= width 0)) (assertion-violation who "not a width" width))
    (unless (string? ellipsis) (assertion-violation who "not a string" ellipsis))
    (if (fx<= (visible-width text) width)
        text
        (let* ([ellipsis (if (fx<= (visible-width ellipsis) width) ellipsis "")]
               [room (fx- width (visible-width ellipsis))]
               [n (string-length text)])
          (let-values ([(out take) (open-string-output-port)])
            (let loop ([i 0] [used 0] [sgr-open? #f] [link-open? #f])
              (define (finish)
                (put-string out ellipsis)
                (when link-open? (put-string out "\x1b;]8;;\x1b;\\"))
                (when sgr-open? (put-string out "\x1b;[0m"))
                (take))
              (cond
                [(fx= i n) (finish)]
                [(char=? (string-ref text i) #\esc)
                 (let ([end (escape-end text i n)])
                   (put-string out text i (fx- end i))
                   (loop end used (sgr-open-after text i end sgr-open?) (link-open-after text i end link-open?)))]
                [else
                 (let ([w (char-width (string-ref text i))])
                   (cond
                     [(fx> (fx+ used w) room) (finish)]
                     [else
                      (put-char out (string-ref text i))
                      (loop (fx+ i 1) (fx+ used w) sgr-open? link-open?)]))])))))))
