(in-package :day4)

(defvar *test-input* (utils:read-grid (utils:read-input "day4_test.txt") :char))
(defvar *input* (utils:read-grid (utils:read-input "day4.txt") :char))

(defun count-neighbors (grid x y)
  (destructuring-bind (width height) (array-dimensions grid)
    (loop for dx from -1 to 1
          sum (loop for dy from -1 to 1
                    count (let ((x_ (+ x dx))
                                (y_ (+ y dy)))
                            (and (not (and (= dx 0) (= dy 0)))
                                 (<= 0 x_) (< x_ width)
                                 (<= 0 y_) (< y_ height)
                                 (char= #\@ (aref grid x_ y_))))))))

(defun find-removable-rolls (grid)
  (destructuring-bind (width height) (array-dimensions grid)
    (loop for x from 0 below width
          append (loop for y from 0 below height
                       when (and (char= #\@ (aref grid x y))
                                 (< (count-neighbors grid x y) 4))
                         collect (cons x y)))))

(defun part1 (input)
  (length (find-removable-rolls input)))

(defun copy-grid (src)
  (destructuring-bind (width height) (array-dimensions src)
    (let ((dst (make-array (list width height))))
      (loop for x from 0 below width
            do (loop for y from 0 below height
                     do (setf (aref dst x y) (aref src x y))))
      dst)))

(defun remove-rolls (grid coords)
  (dolist (coord coords grid)
    (destructuring-bind (x . y) coord
      (setf (aref grid x y) #\.))))

(defun count-rolls (grid)
  (destructuring-bind (width height) (array-dimensions grid)
    (loop for x from 0 below width
          sum (loop for y from 0 below height
                    count (char= #\@ (aref grid x y))))))

(defun keep-removing-rolls (grid)
  (let ((removable (find-removable-rolls grid)))
    (if (not removable)
        grid
        (keep-removing-rolls (remove-rolls grid removable)))))

(defun part2 (input)
  (let ((grid (copy-grid input)))
    (let ((total (count-rolls grid)))
      (- total (count-rolls (keep-removing-rolls grid))))))
