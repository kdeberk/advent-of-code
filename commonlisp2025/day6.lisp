(in-package :day6)

(defun split-line (line)
  (remove-if (lambda (x) (= (length x) 0))
             (str:split #\Space line)))

(defun parse-as-columns-of-numbers (input)
  (let ((lines (mapcar #'split-line
                       (str:split #\Newline input))))
    (append (mapcar (lambda (numbers)
                      (mapcar #'parse-integer numbers))
                    (subseq lines 0 (1- (length lines))))
            (list (mapcar (lambda (fn)
                            (cond ((string= fn "+") #'+)
                                  ((string= fn "*") #'*)
                                  (t nil)))
                          (car (last lines)))))))

(setf *test-input* (utils:read-input "day6_test.txt"))
(setf *input* (utils:read-input "day6.txt"))

(defun part1 (input)
  (let ((input (parse-as-columns-of-numbers input)))
    (let ((fns (car (last input))))
      (loop for i from 0 below (length (car input))
            sum (reduce (nth i fns)
                        (mapcar (lambda (row) (nth i row))
                                (subseq input 0 (1- (length input)))))))))

(defun digits-to-number (digits)
  (if (null digits)
      0
      (reduce (lambda (acc cur)
                (+ (* 10 acc) cur))
              digits)))

(defun remove-nils (seq)
  (remove-if-not #'identity seq))

(defun apply-operator (op numbers)
  (cond ((string= "+" op) (apply #'+ numbers))
        ((string= "*" op) (apply #'* numbers))
        (t nil)))

(defun sum-column (start end grid)
  (destructuring-bind (height width) (array-dimensions grid)
    (declare (ignore width))
    (let ((fn-name (aref grid (1- height) start)))
      (apply-operator fn-name
                      (remove-nils (loop for col from end downto start
                                         collect (digits-to-number
                                                  (remove-nils
                                                   (loop for row from 0 below (1- height)
                                                         collect (let ((c (aref grid row col)))
                                                                   (unless (char= #\Space c)
                                                                     (- (char-code c) (char-code #\0)))))))))))))

(defun sum-columns (start cur grid)
  (destructuring-bind (height width) (array-dimensions grid)
    (cond ((= cur width)
           (sum-column start (1- cur) grid))
          ((char= #\Space (aref grid (1- height) cur))
           (sum-columns start (1+ cur) grid))
          (t
           (+ (sum-column start (- cur 2) grid)
              (sum-columns cur (1+ cur) grid))))))

(defun part2 (input)
  (let ((grid (utils:read-grid input :char)))
    (sum-columns 0 1 grid)))
