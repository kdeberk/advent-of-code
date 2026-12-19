(in-package :day2)

(defun parse-input (s)
  (mapcar (lambda (x) (mapcar #'parse-integer (str:split #\- x)))
          (str:split #\, s)))

(setf *test-input* (parse-input (utils:read-input "day2_test.txt")))
(setf *input* (parse-input (utils:read-input "day2.txt")))

(defun repeat-digits (n k)
  (parse-integer (str:join "" (make-list k :initial-element (format nil "~a" n)))))

(defun next-power-of-ten (n)
  (floor (expt 10 (ceiling (log (1+ n) 10)))))

(defun first-part-of-digits (n k)
  (let ((s (format nil "~a" n)))
    (parse-integer (subseq s 0 (ceiling (/ (length s) k))))))

(defun next-repeated-digits (n k)
  (let ((s (format nil "~a" n)))
    (cond ((= (mod (length s) k) 0)
           (let* ((f (first-part-of-digits n k))
                  (d (repeat-digits f k)))
             (if (<= d n)
                 (repeat-digits (1+ f) k)
                 d)))
          (t
           (repeat-digits (first-part-of-digits (next-power-of-ten n) k) k)))))

(defun find-invalid-ids (range &optional all-ks)
  (destructuring-bind (start end) range
    (let ((all-repeats))
      (loop :for k :from 2 :to (if all-ks
                                   (length (format nil "~a" end))
                                   2)
            :do (do ((cur (next-repeated-digits (1- start) k)
                          (next-repeated-digits cur k)))
                    ((< end cur) all-repeats)
                  (push cur all-repeats)))
      (reduce #'+ (remove-duplicates all-repeats)))))

(defun part1 (input)
  (reduce #'+ (mapcar #'find-invalid-ids input)))

(defun part2 (input)
  (reduce #'+ (mapcar (lambda (x)
                        (find-invalid-ids x t))
                      input)))
