(in-package #:day1)

(defun parse-line (line)
  "Parses a line like L68 into a cons cell (L . 68)"
  (let ((dir (subseq line 0 1))
        (count (parse-integer (subseq line 1))))
    (cons dir count)))

(defvar *input* (mapcar #'parse-line (utils:read-lines "day1.txt")))
(defvar *test-input* (mapcar #'parse-line (utils:read-lines "day1_test.txt")))

(defun mod100 (n)
  (mod n 100))

(defun final-dial-positions (dial sequence)
  "Returns a list of each position after a dial movement."
  (if (null sequence)
      (list dial)
      (destructuring-bind (dir . count) (car sequence)
        (cons dial (final-dial-positions
                    (mod100 (if (string= "L" dir)
                             (- dial count)
                             (+ dial count)))
                    (cdr sequence))))))

(defun part1 (input)
  (count 0 (final-dial-positions 50 input)))

(defun breakup-number (n max)
  "Breakup a large number into a sequence of smaller numbers"
  (let ((hundreds (loop repeat (floor (/ n max)) collect max))
        (remainder (mod n max)))
    (if (= 0 remainder)
        hundreds
        (cons remainder hundreds))))

(defun breakup-dial-sequence (sequence max)
  ;; A single turn can rotate the dial many times, here we break up a large dials into smaller ones such
  ;;  that none is turning the dial more than a single full rotation.
  (mapcan (lambda (dial)
            (destructuring-bind (dir . count) dial
              (mapcar (lambda (n)
                        (cons dir n))
                      (breakup-number count max))))
          sequence))

(defun count-zero-traversals (dial sequence &optional (total 0))
  "We count how many times the dial traversed the 0 position. The dial values can not be larger than 100"
  (if (null sequence)
      total
      (destructuring-bind (dir . count) (car sequence)
        (let ((next-dial (if (string= "L" dir)
                             (- dial count)
                             (+ dial count))))
          (count-zero-traversals (mod next-dial 100)
                                 (cdr sequence)
                                 (+ total
                                    (cond ((= count 100) 1)       ;; full turn
                                          ((= 0 dial) 0)
                                          ((< 0 next-dial 100) 0)
                                          (t 1))))))))

(defun part2 (input)
  (count-zero-traversals 50 (breakup-dial-sequence input 100)))

(test:run-tests
  (test:expect-equal (part1 *input*) 1152)
  (test:expect-equal (part2 *input*) 6671))
