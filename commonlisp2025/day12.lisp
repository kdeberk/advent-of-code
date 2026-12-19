(in-package :day12)

(defun parse-shape (lines)
  "Converts a group of lines into a 2-dimensional list of characters"
  (mapcar (lambda (line)
            (coerce line 'list))
          (subseq (str:split #\Newline lines) 1)))

(defun parse-dimensions (area)
  "Parses a string like 1x2 to produce '(1 2)"
  (mapcar #'parse-integer (str:split #\x area)))

(defun parse-region (line)
  (destructuring-bind (dimensions &rest counts) (str:split #\Space line)
    (cons (parse-dimensions (subseq dimensions 0 (1- (length dimensions))))
          (mapcar #'parse-integer counts))))

(defun parse-input (lines)
  (let ((blocks (str:split (format nil "~%~%") lines)))
    (list
     (mapcar #'parse-shape (subseq blocks 0 (1- (length blocks))))
     (mapcar #'parse-region (str:split #\Newline (car (last blocks)))))))

(defun coverage (shape)
  (loop for line in shape
        sum (count #\# line :test #'char=)))

(defun fits? (shapes area counts)
  (< (loop for count in counts
           for shape in shapes
           sum (* count (coverage shape)))
     (* (car area) (cadr area))))

(setf *test-input* (parse-input (utils:read-input "day12_test.txt")))
(setf *input* (parse-input (utils:read-input "day12.txt")))

(defun part1 (input)
  (destructuring-bind (shapes regions) input
    (loop for region in regions
          when (fits? shapes (car region) (cdr region))
            sum 1)))
