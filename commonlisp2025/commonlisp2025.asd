(ql:quickload '(:str))

(defpackage #:test
  (:use :cl :str)
  (:export :run-tests :expect-equal))

(defpackage #:utils
  (:use :cl :str)
  (:export :read-input :read-lines :read-numbers :stringcase :partial :if-let :read-grid :push-or-inc))

(defpackage #:day1
  (:use :cl))

(defpackage #:day2
  (:use :cl :str))

(defpackage #:day3
  (:use :cl :str))

(defpackage #:day4
  (:use :cl))

(defpackage #:day5
  (:use :cl))

(defpackage #:day6
  (:use :cl))

(defpackage #:day7
  (:use :cl))

(defpackage #:day8
  (:use :cl))

(defpackage #:day9
  (:use :cl))

(defpackage #:day10
  (:use :cl))

(defpackage #:day11
  (:use :cl))

(defpackage #:day12
  (:use :cl))

(asdf:defsystem "commonlisp2025"
  :description "Code for the Advent of Code 2025 Challenge"
  :depends-on (:str)
  :components ((:file "utils")
               (:file "test")
               (:file "day1" :depends-on ("utils" "test"))
               (:file "day2" :depends-on ("utils"))
               (:file "day3" :depends-on ("utils"))
               (:file "day4" :depends-on ("utils"))
               (:file "day5" :depends-on ("utils"))
               (:file "day6" :depends-on ("utils"))
               (:file "day7" :depends-on ("utils"))
               (:file "day8" :depends-on ("utils"))
               (:file "day9" :depends-on ("utils"))
               (:file "day10" :depends-on ("utils"))
               (:file "day11" :depends-on ("utils"))
               (:file "day12" :depends-on ("utils"))))

;; Run on the command line:
;; > sbcl --load commonlisp2025.asd --eval '(asdf:load-system "commonlisp2025")'
;;
;; or
;;
;; In this buffer: C-c C-l (or slime-load-file)
;; Then in *slime*: (asdf:load-system "commonlisp2025")
