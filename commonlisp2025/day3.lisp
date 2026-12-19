(in-package :day3)

(defun parse-line (line)
  (mapcar #'digit-char-p (coerce line 'list)))

(defvar *test-input* (mapcar #'parse-line (utils:read-lines "day3_test.txt")))
(defvar *input* (mapcar #'parse-line (utils:read-lines "day3.txt")))

(defun highest-voltage (ns k)
  (if (= k 1)
      (list (apply #'max ns))
      (let ((digit (apply #'max (subseq ns 0 (- (length ns) (1- k))))))
        (cons digit (highest-voltage (subseq ns (1+ (position digit ns))) (1- k))))))

(defun list-to-number (ns)
  (reduce (lambda (acc cur)
            (+ (* acc 10) cur))
          ns))

(defun part1 (input)
  (reduce #'+ (mapcar (lambda (line) (list-to-number (highest-voltage line 2))) input)))

(defun part2 (input)
  (reduce #'+ (mapcar (lambda (line) (list-to-number (highest-voltage line 12))) input)))
