(in-package :day5)

(defun parse-input (lines)
  (let ((empty (position "" lines :test #'string=)))
    (list (mapcar (lambda (line)
                    (mapcar #'parse-integer (str:split #\- line)))
                  (subseq lines 0 empty))
          (mapcar #'parse-integer (subseq lines (1+ empty))))))

(defvar *test-input* (parse-input (utils:read-lines "day5_test.txt")))
(defvar *input* (parse-input (utils:read-lines "day5.txt")))

(defun part1 (input)
  (destructuring-bind (ranges queries) input
    (loop for query in queries
          count (find query ranges :test (lambda (_ range)
                                           (destructuring-bind (start end) range
                                             (<= start query end)))))))

(defun ranges-overlap? (a b)
  (destructuring-bind (sa ea) a
    (destructuring-bind (sb eb) b
      (if (< eb ea)
          (overlap? b a)
          (not (< ea sb))))))

(defun merge-ranges (a b)
  (destructuring-bind (sa ea) a
    (destructuring-bind (sb eb) b
      (list (min sa sb)
            (max ea eb)))))

(defun merge-overlapping-ranges (ranges)
  (cond ((<= (length ranges) 1) ranges)
        ((ranges-overlap? (car ranges) (cadr ranges))
         (merge-overlapping-ranges
          (cons (merge-ranges (car ranges) (cadr ranges))
                (cddr ranges))))
        (t (cons (car ranges)
                 (merge-overlapping-ranges (cdr ranges))))))

(defun size-of-range (range)
  (destructuring-bind (start end) range
    (1+ (- end start))))

(defun part2 (input)
  (let ((ranges (merge-overlapping-ranges (sort (first input) #'< :key #'car))))
    (loop for range in ranges
          sum (size-of-range range))))
