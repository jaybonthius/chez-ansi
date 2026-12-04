(import (chezscheme) (test) (ansi))

(define-syntax raised
  (syntax-rules ()
    [(_ e) (guard (c [#t c]) e #f)]))

(define (caps depth . features)
  (make-capabilities depth ((enum-set-constructor (terminal-features)) features)))

(define plain (caps 'none))
(define no-color (caps 'none 'interactive))
(define ansi16 (caps 'ansi16 'interactive))
(define ansi256 (caps 'ansi256 'interactive))
(define truecolor (caps 'truecolor 'interactive))
(define forced16 (caps 'ansi16))

(define orange (make-rgb 255 128 0))

(define (esc . parts) (apply string-append (map (lambda (p) (if (string? p) p (string #\esc))) parts)))

(test "capabilities hold a depth and features"
  (let ([c (make-capabilities (color-depth ansi256) (terminal-features interactive unicode))])
    (check-equal? 'ansi256 (capabilities-color c))
    (check (capabilities-interactive? c))
    (check (capabilities-unicode? c)))
  (let ([c (make-capabilities (color-depth none) (terminal-features))])
    (check (not (capabilities-interactive? c)))
    (check (not (capabilities-unicode? c))))
  (check (assertion-violation? (raised (make-capabilities 'ansi512 (terminal-features)))))
  (check (assertion-violation? (raised (make-capabilities 'none '(interactive))))))

(test "paint writes nothing but the text when the stream takes no styles"
  (check-equal? "Building" (paint plain (make-style (color-name green) #f (text-attributes bold)) "Building")))

(test "paint keeps attributes and drops colours when colour is off on a terminal"
  (check-equal? (esc 'e "[1mBuilding" 'e "[0m")
    (paint no-color (make-style (color-name green) (color-name black) (text-attributes bold)) "Building")))

(test "paint at 16 colours: names, bright names, backgrounds and attributes"
  (check-equal? (esc 'e "[1;32mBuilding" 'e "[0m")
    (paint ansi16 (make-style (color-name green) #f (text-attributes bold)) "Building"))
  (check-equal? (esc 'e "[91;44mx" 'e "[0m")
    (paint ansi16 (make-style (color-name bright-red) (color-name blue) (text-attributes)) "x"))
  (check-equal? (esc 'e "[2;3;4;7;9mx" 'e "[0m")
    (paint ansi16 (make-style #f #f (text-attributes strikethrough inverse underline italic dim)) "x"))
  (check-equal? (esc 'e "[102mx" 'e "[0m")
    (paint forced16 (make-style #f (color-name bright-green) (text-attributes)) "x"))
  (check-equal? "x" (paint ansi16 (make-style #f #f (text-attributes)) "x")))

(test "paint at 256 colours and truecolor"
  (check-equal? (esc 'e "[38;5;208mx" 'e "[0m") (paint ansi256 (make-style 208 #f (text-attributes)) "x"))
  (check-equal? (esc 'e "[48;5;17mx" 'e "[0m") (paint truecolor (make-style #f 17 (text-attributes)) "x"))
  (check-equal? (esc 'e "[38;2;255;128;0mx" 'e "[0m") (paint truecolor (make-style orange #f (text-attributes)) "x")))

(test "paint lowers a colour to the depth the stream supports"
  (check-equal? (esc 'e "[38;5;208mx" 'e "[0m") (paint ansi256 (make-style orange #f (text-attributes)) "x"))
  (check-equal? (esc 'e "[38;5;244mx" 'e "[0m")
    (paint ansi256 (make-style (make-rgb 128 128 128) #f (text-attributes)) "x"))
  (check-equal? (esc 'e "[33mx" 'e "[0m") (paint ansi16 (make-style orange #f (text-attributes)) "x"))
  (check-equal? (esc 'e "[91mx" 'e "[0m") (paint ansi16 (make-style 196 #f (text-attributes)) "x"))
  (check-equal? (esc 'e "[33mx" 'e "[0m") (paint ansi16 (make-style 3 #f (text-attributes)) "x"))
  (check-equal? (esc 'e "[37mx" 'e "[0m") (paint ansi16 (make-style 255 #f (text-attributes)) "x")))

(test "styles refuse what is not a colour or a set of attributes"
  (check (assertion-violation? (raised (make-style 'teal #f (text-attributes)))))
  (check (assertion-violation? (raised (make-style 256 #f (text-attributes)))))
  (check (assertion-violation? (raised (make-style #f #f '(bold)))))
  (check (assertion-violation? (raised (make-rgb 0 0 256))))
  (check (assertion-violation? (raised (paint ansi16 (make-style #f #f (text-attributes)) 'x)))))

(test "hyperlinks and window titles reach a terminal only"
  (check-equal? (esc 'e "]8;;https://example.com" 'e "\\site" 'e "]8;;" 'e "\\")
    (hyperlink ansi16 "https://example.com" "site"))
  (check-equal? "site" (hyperlink plain "https://example.com" "site"))
  (check-equal? (esc 'e "]2;build" 'e "\\") (window-title no-color "build"))
  (check-equal? "" (window-title forced16 "build")))

(test "control sequences"
  (check-equal? (esc 'e "[3A") (cursor-up 3))
  (check-equal? "" (cursor-up 0))
  (check (assertion-violation? (raised (cursor-up -1))))
  (check-equal? (esc 'e "[2K") erase-line)
  (check-equal? (esc 'e "[J") erase-below)
  (check-equal? "\r" carriage-return)
  (check (for-all immutable-string? (list erase-line erase-below carriage-return))))

(test "visible-width skips CSI and OSC sequences and counts columns"
  (check-equal? 3 (visible-width "abc"))
  (check-equal? 2 (visible-width (esc 'e "[1;32mok" 'e "[0m")))
  (check-equal? 4 (visible-width (esc 'e "]8;;https://example.com" 'e "\\site" 'e "]8;;" 'e "\\")))
  (check-equal? 4 (visible-width (esc 'e "]8;;https://example.com\x7;site" 'e "]8;;\x7;")))
  (check-equal? 4 (visible-width "中文"))
  (check-equal? 2 (visible-width "😀"))
  (check-equal? 2 (visible-width "🫠"))
  (check-equal? 2 (visible-width "⚠\xFE0F;"))
  (check-equal? 4 (visible-width "❤\xFE0F;✔\xFE0F;"))
  (check-equal? 1 (visible-width "e\x301;"))
  (check-equal? 1 (visible-width "✔"))
  (check-equal? 1 (visible-width "⠋"))
  (check-equal? 2 (visible-width "Ａ"))
  (check-equal? 0 (visible-width "\x0;\x7;\x7f;"))
  (check-equal? 0 (visible-width "")))

(test "truncate-to-width cuts to the width with the ellipsis, and keeps a text that fits"
  (check-equal? "hello w…" (truncate-to-width "hello world" 8 "…"))
  (check-equal? "hello..." (truncate-to-width "hello world" 8 "..."))
  (let ([fits "hello"]) (check (eq? fits (truncate-to-width fits 5 "…"))))
  (check-equal? "中文…" (truncate-to-width "中文字符串" 5 "…"))
  (check-equal? "中…" (truncate-to-width "中文字符串" 4 "…"))
  (check-equal? "e\x301;…" (truncate-to-width "e\x301;e\x301;e\x301;" 2 "…"))
  (check-equal? "he" (truncate-to-width "hello" 2 "..."))
  (check-equal? "" (truncate-to-width "hello" 0 "…")))

(test "truncate-to-width closes an open style and an open hyperlink"
  (check-equal? (esc 'e "[32mgree…" 'e "[0m") (truncate-to-width (esc 'e "[32mgreen text" 'e "[0m") 5 "…"))
  (check-equal? (esc 'e "[32mab" 'e "[0mc…") (truncate-to-width (esc 'e "[32mab" 'e "[0mcdef") 4 "…"))
  (check-equal? (esc 'e "]8;;u" 'e "\\lin…" 'e "]8;;" 'e "\\")
    (truncate-to-width (esc 'e "]8;;u" 'e "\\link text" 'e "]8;;" 'e "\\") 4 "…")))

(test "strip-sequences removes CSI, OSC and two-byte escape sequences and keeps the text"
  (check-equal? "error: x" (strip-sequences (esc 'e "[1;31merror" 'e "[0m: x")))
  (check-equal? "site" (strip-sequences (esc 'e "]8;;https://example.com" 'e "\\site" 'e "]8;;\x7;")))
  (check-equal? "ab" (strip-sequences (esc "a" 'e "7b")))
  (check-equal? "up" (strip-sequences (esc "up" 'e "[2A" 'e "[K")))
  (check-equal? "tab\tstays" (strip-sequences "tab\tstays"))
  (check-equal? "" (strip-sequences (esc 'e "[")))
  (check (assertion-violation? (raised (strip-sequences 'x)))))

(test "a cut text is never wider than the width"
  (let ([texts (list "hello world" "中文字符串中文" "😀a😀b😀c" "e\x301;x\x301;中y" (esc 'e "[1m中" 'e "[0m文字")
                     "Ａｂｃ" "⠋ building ✔ done…" "🫠🫠🫠" "⚠\xFE0F; deprecated ⚠\xFE0F;")])
    (for-each
      (lambda (text)
        (do ([width 0 (+ width 1)]) ((> width 16))
          (for-each
            (lambda (ellipsis)
              (let ([cut (truncate-to-width text width ellipsis)])
                (unless (<= (visible-width cut) width)
                  (check-equal? (list text width ellipsis '<=) (list text width ellipsis (visible-width cut))))))
            '("…" "..." ""))))
      texts)))
