;;;; -- Tests --

(in-package #:cl-colorist/tests)

(defvar *check-count* 0
  "Number of assertions made by the current test run.")

(defparameter *compiled-style*
  #.(make-style
     :foreground (indexed-color 114 :fallback :green)
     :background (indexed-color 236 :fallback :black)
     :bold t)
  "A read-time STYLE that requires a load form when this file is compiled.")

(defparameter *compiled-rgb-style*
  #.(make-style
     :foreground (hex-color "#fce04d")
     :background (rgb-color 25 60 184 :fallback (indexed-color 19 :fallback :blue)))
  "A read-time STYLE with 24-bit colors and both derived and explicit fallbacks.")

(defun check-equal (expected actual)
  "Assert that EXPECTED and ACTUAL are EQUAL."
  (incf *check-count*)
  (unless (equal expected actual)
    (error "Expected ~S, got ~S." expected actual)))

(defun check-signals-error (function &key (type 'error))
  "Assert that calling FUNCTION signals a condition of TYPE."
  (incf *check-count*)
  (let ((signaled-p nil))
    (handler-case (funcall function)
      (error (condition)
        (unless (typep condition type)
          (error "Expected ~S, got ~S." type condition))
        (setf signaled-p t)))
    (unless signaled-p
      (error "Expected an error, but the call returned."))))

(defun escape-sequence (body)
  "Return an ANSI escape sequence whose bytes after ESC are BODY."
  (format nil "~c~a" (code-char 27) body))

(defun test-basic-colors ()
  "Check all foreground and background basic ANSI colors."
  (let ((names '(:black :red :green :yellow :blue :magenta :cyan :white
                 :bright-black :bright-red :bright-green :bright-yellow
                 :bright-blue :bright-magenta :bright-cyan :bright-white)))
    (check-equal names (basic-color-names))
    (loop for name in names
          for foreground-code in '(30 31 32 33 34 35 36 37
                                   90 91 92 93 94 95 96 97)
          for background-code in '(40 41 42 43 44 45 46 47
                                   100 101 102 103 104 105 106 107)
          do (check-equal (escape-sequence (format nil "[~dm" foreground-code))
                          (sgr-sequence (make-style :foreground name)
                                        :level :basic))
             (check-equal (escape-sequence (format nil "[~dm" background-code))
                          (sgr-sequence (make-style :background name)
                                        :level :basic)))))

(defun test-indexed-colors ()
  "Check indexed colors and their basic fallbacks."
  (let ((green (indexed-color 114 :fallback :green)))
    (check-equal :indexed (color-kind green))
    (check-equal 114 (color-value green))
    (check-equal :green (color-fallback green))
    (check-equal (escape-sequence "[38;5;114m")
                 (sgr-sequence (make-style :foreground green)
                               :level :indexed))
    (check-equal (escape-sequence "[32m")
                 (sgr-sequence (make-style :foreground green)
                               :level :basic))
    (check-equal (escape-sequence "[48;5;236m")
                 (sgr-sequence
                  (make-style :background (indexed-color 236
                                                         :fallback :black))
                  :level :indexed)))
  (check-signals-error (lambda () (indexed-color -1)))
  (check-signals-error (lambda () (indexed-color 256)))
  (check-signals-error (lambda () (indexed-color 20 :fallback :orange))
                       :type 'color-type-error))

(defun test-rgb-colors ()
  "Check 24-bit colors, derived and explicit fallbacks, and hex parsing."
  (loop for (name . channels) in colorist::+basic-color-values+
        do (check-equal name (color-fallback (apply #'rgb-color channels))))
  (check-equal :red (color-fallback (rgb-color 230 0 0)))
  (check-equal :bright-red (color-fallback (rgb-color 231 0 0)))
  (let ((yellow (hex-color "#fce04d"))
        (blue   (hex-color "193cb8")))
    (check-equal :rgb (color-kind yellow))
    (check-equal '(252 224 77) (color-value yellow))
    (check-equal 221 (color-indexed-fallback yellow))
    (check-equal :bright-yellow (color-fallback yellow))
    (check-equal 25 (color-indexed-fallback blue))
    (check-equal :blue (color-fallback blue))
    (check-equal (escape-sequence "[38;2;252;224;77m")
                 (sgr-sequence (make-style :foreground yellow)
                               :level :truecolor))
    (check-equal (escape-sequence "[48;2;25;60;184m")
                 (sgr-sequence (make-style :background blue)
                               :level :truecolor))
    (check-equal (escape-sequence "[38;5;221m")
                 (sgr-sequence (make-style :foreground yellow)
                               :level :indexed))
    (check-equal (escape-sequence "[93m")
                 (sgr-sequence (make-style :foreground yellow)
                               :level :basic))
    (check-equal "" (sgr-sequence (make-style :foreground yellow)
                                  :level :none)))
  (check-equal (escape-sequence "[38;5;114m")
               (sgr-sequence (make-style :foreground (indexed-color 114))
                             :level :truecolor))
  (check-equal (escape-sequence "[44m")
               (sgr-sequence (make-style :background :blue)
                             :level :truecolor))
  (let ((explicit (rgb-color 25 60 184
                             :fallback (indexed-color 19 :fallback :bright-blue)))
        (named    (rgb-color 1 2 3 :fallback :red))
        (gray     (rgb-color 128 128 128))
        (black    (rgb-color 0 0 0))
        (white    (rgb-color 255 255 255)))
    (check-equal 19 (color-indexed-fallback explicit))
    (check-equal :bright-blue (color-fallback explicit))
    (check-equal 16 (color-indexed-fallback named))
    (check-equal :red (color-fallback named))
    (check-equal 244 (color-indexed-fallback gray))
    (check-equal :bright-black (color-fallback gray))
    (check-equal 16 (color-indexed-fallback black))
    (check-equal 231 (color-indexed-fallback white))
    (check-equal :bright-white (color-fallback white)))
  (check-equal (escape-sequence "[38;2;252;224;77;48;2;25;60;184m")
               (sgr-sequence *compiled-rgb-style* :level :truecolor))
  (check-equal (escape-sequence "[38;5;221;48;5;19m")
               (sgr-sequence *compiled-rgb-style* :level :indexed))
  (check-equal (escape-sequence "[93;44m")
               (sgr-sequence *compiled-rgb-style* :level :basic))
  (check-signals-error (lambda () (rgb-color 256 0 0)))
  (check-signals-error (lambda () (rgb-color 0 -1 0)))
  (check-signals-error (lambda () (rgb-color 0 0 0 :fallback :orange))
                       :type 'color-type-error)
  (dolist (string '("#12" "zzzzzz" "##193cb8" "#193cb8ff"))
    (check-signals-error (lambda () (hex-color string))
                         :type 'color-type-error)))

(defun test-style-rendering ()
  "Check attributes, reset behavior and one-shot rendering."
  (check-equal (escape-sequence "[1;38;5;114;48;5;236m")
               (sgr-sequence *compiled-style* :level :indexed))
  (check-equal (escape-sequence "[1;3;4;7;96;40m")
               (sgr-sequence (make-style :foreground :bright-cyan
                                         :background :black
                                         :bold       t
                                         :italic     t
                                         :underline  t
                                         :reverse    t)
                             :level :basic))
  (check-equal (escape-sequence "[2m")
               (sgr-sequence (make-style :faint t) :level :basic))
  (check-equal "" (sgr-sequence (make-style) :level :indexed))
  (check-equal "" (sgr-sequence (make-style :bold t) :level :none))
  (check-equal (escape-sequence "[0m") (reset-sequence :level :basic))
  (check-equal "" (reset-sequence :level :none))
  (check-equal (concatenate 'string
                            (escape-sequence "[1;32m")
                            "ready"
                            (escape-sequence "[0m"))
               (colorize "ready"
                         (make-style :foreground :green :bold t)
                         :level :basic))
  (check-equal (concatenate 'string (escape-sequence "[31m") "error")
               (paint "error" :foreground :red :level :basic :reset nil))
  (check-equal "plain" (paint "plain" :foreground :red :level :none))
  (check-signals-error (lambda () (make-style :bold t :faint t))
                       :type 'style-conflict-error)
  (check-equal '(:bold :faint)
               (handler-case (make-style :bold t :faint t)
                 (style-conflict-error (condition)
                   (style-conflict-error-attributes condition))))
  (check-signals-error (lambda () (make-style :foreground :orange))
                       :type 'color-type-error))

(defun test-color-levels ()
  "Check environment capability detection and dynamic overrides."
  (labels ((getter (bindings)
             (lambda (name)
               (rest (assoc name bindings :test #'string=)))))
    (check-equal :none
                 (terminal-color-level
                  :getenv (getter '(("NO_COLOR" . "")
                                    ("TERM" . "xterm-256color")))))
    (check-equal :none
                 (terminal-color-level
                  :getenv (getter '(("TERM" . "dumb")))))
    (check-equal :indexed
                 (terminal-color-level
                  :getenv (getter '(("TERM" . "xterm-256color")))))
    (check-equal :truecolor
                 (terminal-color-level
                  :getenv (getter '(("TERM" . "xterm")
                                    ("COLORTERM" . "truecolor")))))
    (check-equal :truecolor
                 (terminal-color-level
                  :getenv (getter '(("TERM" . "xterm-256color")
                                    ("COLORTERM" . "24bit")))))
    (check-equal :indexed
                 (terminal-color-level
                  :getenv (getter '(("TERM" . "xterm")
                                    ("COLORTERM" . "256")))))
    (check-equal :basic
                 (terminal-color-level
                  :getenv (getter '(("TERM" . "xterm"))))))
  (let ((*color-level* :none))
    (check-equal :none (effective-color-level))
    (check-equal :indexed (effective-color-level :indexed)))
  (check-signals-error
   (lambda ()
     (let ((*color-level* :millions))
       (effective-color-level)))))

(defun test-ansi-parsing ()
  "Check stripping and visible counting for common ANSI forms."
  (let* ((escape  (code-char 27))
         (styled  (concatenate 'string
                               "a"
                               (escape-sequence "[31m")
                               "red"
                               (escape-sequence "[0m")
                               "b"))
         (osc     (format nil "left~c]0;title~cright" escape (code-char 7)))
         (st-osc  (format nil "left~c]8;;https://example.com~c\\link~c]8;;~c\\right"
                          escape escape escape escape))
         (dcs-with-bel
           (format nil "left~cPqhidden~cstill-hidden~c\\right"
                   escape (code-char 7) escape))
         (canceled-osc
           (format nil "left~c]title~cvisible" escape (code-char #x18)))
         (canceled-csi
           (format nil "left~c[31~cvisible" escape (code-char #x1a)))
         (charset (format nil "a~c(Bb" escape))
         (c1-csi  (format nil "a~c31mb" (code-char #x9b))))
    (check-equal "aredb" (strip-ansi styled))
    (check-equal 5 (visible-length styled))
    (check-equal 6 (ansi-control-end styled 1))
    (check-equal nil (ansi-control-end styled 0))
    (check-signals-error (lambda () (ansi-control-end styled (length styled)))
                         :type 'text-index-error)
    (check-equal "leftright" (strip-ansi osc))
    (check-equal "leftlinkright" (strip-ansi st-osc))
    (check-equal "leftright" (strip-ansi dcs-with-bel))
    (check-equal "leftvisible" (strip-ansi canceled-osc))
    (check-equal "leftvisible" (strip-ansi canceled-csi))
    (check-equal 11 (visible-length canceled-osc))
    (check-equal "ab" (strip-ansi charset))
    (check-equal "ab" (strip-ansi c1-csi))
    (dolist (prefix (list (escape-sequence "[31") (format nil "~c31" (code-char #x9b))))
      (let ((text (concatenate 'string "a" prefix (escape-sequence "[0m") "b")))
        (check-equal (1+ (length prefix)) (ansi-control-end text 1))
        (check-equal "ab" (strip-ansi text))
        (check-equal 2 (visible-length text))))
    (check-equal "ok" (strip-ansi (format nil "ok~c[31" escape)))
    (check-equal 2
                 (visible-length
                  (paint "λx" :foreground :cyan :level :basic)))))

(defun strip-ansi-chunks (chunks)
  "Strip ANSI controls from CHUNKS with one parser across all writes."
  (let ((parser (make-ansi-parser)))
    (with-output-to-string (output)
      (dolist (chunk chunks)
        (loop for character across chunk
              when (ansi-parser-accept-p parser character)
                do (write-char character output))))))

(defun test-incremental-ansi-parsing ()
  "Check split controls against the whole-string parser and explicit expected text."
  (let* ((escape (code-char 27))
         (cases
           (append
            (list
             (list (format nil "abcx~cz" (code-char 127))
                   (list (format nil "a~c[31mb~c[0mc~cz" escape escape escape)
                         (format nil "x~c~cy~c]title" (code-char 127) (code-char #x9b) escape)
                         (string escape) "\\" "z"))
             (list "abc"
                   (list (format nil "a~c[" escape) "31" (format nil "mb~c[" escape) "0m" "c"))
             (list "ab" (list "a" (string (code-char #x9b)) "y" "b"))
             (list "ab" (list (format nil "a~c[31" escape) (string escape) "[0mb"))
             (list "ab" (list (format nil "a~c31~c" (code-char #x9b) escape) "[0mb"))
             (list "leftlinkright"
                   (list (format nil "left~c]8;;https://example.invalid" escape)
                         (string escape) "\\link" (string escape) "]8;;"
                         (string escape) "\\right"))
             (list "leftright" (list (format nil "left~c]title" escape) (string (code-char 7)) "right"))
             (list "leftright" (list (format nil "left~c]title~c" escape escape)
                                     (string escape) "\\right"))
             (list "ab" (list (format nil "a~c(" escape) "B" "b"))
             (list "leftright" (list (format nil "left~c[31" escape) (string (code-char #x18)) "right"))
             (list "leftright" (list (format nil "left~c]title" escape) (string (code-char #x1a)) "right"))
             (list "left" (list (format nil "left~c[" escape) "31"))
             (list "left" (list (format nil "left~c]title" escape) (string escape)))
             (list (format nil "a~c~c~cb" #\Newline #\Tab (code-char 127))
                   (list "a" (format nil "~c~c~c" #\Newline #\Tab (code-char 127)) "b")))
            (loop for introducer in '(#\P #\X #\^ #\_)
                  collect (list "leftright"
                                (list (format nil "left~c~cpayload" escape introducer)
                                      (string (code-char 7)) "still-hidden"
                                      (string escape) "\\right")))
            (loop for code in '(#x90 #x98 #x9d #x9e #x9f)
                  collect (list "leftright"
                                (list (format nil "left~cpayload" (code-char code))
                                      (string (code-char #x9c)) "right"))))))
    (dolist (case cases)
      (destructuring-bind (expected chunks) case
        (check-equal expected (strip-ansi-chunks chunks))
        (check-equal expected (strip-ansi (apply #'concatenate 'string chunks))))))
  (let ((parser (make-ansi-parser)))
    (check-equal nil (ansi-parser-accept-p parser (code-char 27)))
    (check-equal nil (ansi-parser-accept-p parser #\P))
    (check-equal 0 (loop repeat 100000 count (ansi-parser-accept-p parser #\a)))
    (check-equal nil (ansi-parser-accept-p parser (code-char 27)))
    (check-equal nil (ansi-parser-accept-p parser #\\))
    (check-equal t (ansi-parser-accept-p parser #\x)))
  (let ((first  (make-ansi-parser))
        (second (make-ansi-parser)))
    (ansi-parser-accept-p first (code-char #x9b))
    (check-equal t (ansi-parser-accept-p second #\x))
    (check-equal nil (ansi-parser-accept-p first #\y))
    (check-equal t (ansi-parser-accept-p first #\x))))

(defun run-tests ()
  "Run the cl-colorist test suite and return true on success."
  (setf *check-count* 0)
  (test-basic-colors)
  (test-indexed-colors)
  (test-rgb-colors)
  (test-style-rendering)
  (test-color-levels)
  (test-ansi-parsing)
  (test-incremental-ansi-parsing)
  (format t "~&~:d cl-colorist checks passed.~%" *check-count*)
  t)
