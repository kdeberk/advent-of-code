(in-package :day7)

(defvar *test-input* (utils:read-grid (utils:read-input "day7_test.txt") :char))
(defvar *input* (utils:read-grid (utils:read-input "day7.txt") :char))

(defun find-beam-start (grid)
  (destructuring-bind (height width) (array-dimensions grid)
    (declare (ignore height))
    (position #\S (loop for x from 0 below width
                        collect (aref grid 0 x)))))

(defun merge-duplicates (tachyons)
  (let ((counts (make-hash-table)))
    (dolist (tachyon tachyons)
      (incf (gethash (car tachyon) counts 0) (cdr tachyon)))
    (loop for k being the hash-keys of counts
          for v being the hash-values of counts
          collect (cons k v))))

(defun follow-beam-paths (grid tachyons &optional (y 0) (n-splits 0))
  "Single function solves both parts 1 and 2.
   tachyons is a list of (x-pos . count) tuples.
   Iterate row by row and after processing all splits in each row, merge the tachyons with the same x-pos values and sum their counts."
  (destructuring-bind (height width) (array-dimensions grid)
    (declare (ignore width))
    (if (= height y)
        (list n-splits
              (apply #'+ (mapcar #'cdr tachyons)))
        (follow-beam-paths grid
                           (merge-duplicates (mapcan (lambda (tachyon)
                                                       (destructuring-bind (x . count) tachyon
                                                         (if (char= (aref grid y x) #\^)
                                                             ;; Split beam into two positions, keep count for both
                                                             (list (cons (1- x) count) (cons (1+ x) count))
                                                             ;; No split was found for this
                                                             (list tachyon))))
                                                     tachyons))
                           (1+ y)
                           (+ n-splits (count-if (lambda (tachyon)
                                                   (char= (aref grid y (car tachyon)) #\^))
                                                 tachyons))))))

(defun part1 (input)
  (let ((start (find-beam-start input)))
    (car (follow-beam-paths input (list (cons start 1)) 0 0))))

(defun part2 (input)
  (let ((start (find-beam-start input)))
    (cadr (follow-beam-paths input (list (cons start 1)) 0 0))))
