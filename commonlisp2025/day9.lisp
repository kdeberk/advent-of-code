(in-package :day9)

(defun parse-input (lines)
  (mapcar (lambda (line)
            (destructuring-bind (x y) (str:split "," line)
              (cons (parse-integer x) (parse-integer y))))
          lines))

(setf *test-input* (parse-input (utils:read-lines "day9_test.txt")))
(setf *input* (parse-input (utils:read-lines "day9.txt")))

(defun surface (square)
  (let ((a (car square))
        (b (cdr square)))
    (* (1+ (abs (- (car a) (car b))))
       (1+ (abs (- (cdr a) (cdr b)))))))

(defun gather-squares (tiles)
  (if (null tiles)
      nil
      (let ((a (car tiles)))
        (nconc (loop for b in (cdr tiles)
                     collect (normalize-square (cons a b)))
               (gather-squares (cdr tiles))))))

(defun normalize-square (square)
  (let ((left   (min (caar square) (cadr square)))
        (right  (max (caar square) (cadr square)))
        (top    (min (cdar square) (cddr square)))
        (bottom (max (cdar square) (cddr square))))
    (cons (cons left top) (cons right bottom))))

(defun part1 (tiles)
  (apply #'max (mapcar #'surface (gather-squares tiles))))

(defun gather-lines (tiles)
  (loop for ts on tiles
        collect (let ((begin (car ts))
                      (end (or (cadr ts)
                               (car tiles))))
                  (cons begin end))))

(defun gather-vertical-lines (lines)
  "vertical lines have the same x value"
  (let ((h (make-hash-table)))
    (loop for line in lines
          do (let ((begin-x (caar line))
                   (begin-y (cdar line))
                   (end-x (cadr line))
                   (end-y (cddr line)))
               (when (= begin-x end-x)
                 (push (cons (min begin-y end-y) (max begin-y end-y)) (gethash begin-x h))))
          finally (return h))))

(defun gather-horizontal-lines (lines)
  "horizontal lines have the same y value"
  (let ((h (make-hash-table)))
    (loop for line in lines
          do (let ((begin-x (caar line))
                   (begin-y (cdar line))
                   (end-x (cadr line))
                   (end-y (cddr line)))
               (when (= begin-y end-y)
                 (push (cons (min begin-x end-x) (max begin-x end-x)) (gethash begin-y h))))
          finally (return h))))

(defun mark-positions (tiles)
  (let ((xs (loop for x in (sort (remove-duplicates (mapcar #'car tiles)) #'<)
                  append (list x (1+ x))))
        (ys (loop for y in (sort (remove-duplicates (mapcar #'cdr tiles)) #'<)
                  append (list y (1+ y))))
        (points (make-hash-table :test #'equal))
        (x-neighbors (make-hash-table :test #'equal))
        (y-neighbors (make-hash-table :test #'equal)))

    ;; Gather all neighbors
    (loop for y_ on (cons 0 ys)
          do (let ((y (car y_))
                   (next-y (cadr y_)))
               (when next-y
                 (push next-y (gethash y y-neighbors))
                 (push y (gethash next-y y-neighbors)))))

    (loop for x_ on (cons 0 xs)
          do (let ((x (car x_))
                   (next-x (cadr x_)))
               (when next-x
                 (push next-x (gethash x x-neighbors))
                 (push x (gethash next-x x-neighbors)))))

    ;; Find all the walls
    (let* ((lines (gather-lines tiles))
           (verticals (gather-vertical-lines lines))
           (horizontals (gather-horizontal-lines lines)))
      (loop for x being the hash-keys of verticals
            for y-ranges being the hash-values of verticals
            do (loop for y-range in y-ranges
                     do (destructuring-bind (y-start . y-end) y-range
                          (loop for y in (remove-if-not (lambda (y)
                                                          (<= y-start y y-end))
                                                        ys)
                                do (setf (gethash (cons x y) points) :wall)))))

      (loop for y being the hash-keys of horizontals
            for x-ranges being the hash-values of horizontals
            do (loop for x-range in x-ranges
                     do (destructuring-bind (x-start . x-end) x-range
                          (loop for x in (remove-if-not (lambda (x)
                                                          (<= x-start x x-end))
                                                        xs)
                                do (setf (gethash (cons x y) points) :wall)))))

      ;; Do a BFS, marking all points outside the walls.
      (let ((queue (list (cons 0 0))))
        (loop while queue
              do (let ((xy (pop queue)))
                   (unless (gethash xy points)
                     (setf (gethash xy points) :outside
                           queue (append queue
                                         (mapcar (lambda (y)
                                                   (cons (car xy) y))
                                                 (gethash (cdr xy) y-neighbors))
                                         (mapcar (lambda (x)
                                                   (cons x (cdr xy)))
                                                 (gethash (car xy) x-neighbors))))))))
      points)))

(defun render-map (tiles &key square marked)
  (let ((X (+ 2 (apply #'max (mapcar #'car tiles))))
        (Y (+ 2 (apply #'max (mapcar #'cdr tiles)))))
    (let ((g (make-array (list X Y) :initial-element #\.))
          (lines (gather-lines tiles)))
      (let ((verticals (gather-vertical-lines lines))
            (horizontals (gather-horizontal-lines lines)))
        (loop for y being the hash-keys of horizontals
              for x-ranges being the hash-values of horizontals
              do (loop for x-range in x-ranges
                       do (destructuring-bind (x1 . x2) x-range
                            (loop for x from (min x1 x2) to (max x1 x2)
                                  do (setf (aref g x y) #\#)))))

        (loop for x being the hash-keys of verticals
              for y-ranges being the hash-values of verticals
              do (loop for y-range in y-ranges
                       do (destructuring-bind (y1 . y2) y-range
                            (loop for y from (min y1 y2) to (max y1 y2)
                                  do (setf (aref g x y) #\#))))))

      (when square
        (loop for x from (caar square) to (cadr square)
              do (loop for y from (cdar square) to (cddr square)
                       do (setf (aref g x y) #\o))))

      (loop for tile in tiles
            do (setf (aref g (car tile) (cdr tile)) #\X))

      (when marked
        (loop for xy being the hash-keys of marked
              for mark being the hash-values of marked
              do (cond ((eq mark :wall)
                        (setf (aref g (car xy) (cdr xy)) #\W))
                       ((eq mark :outside)
                        (setf (aref g (car xy) (cdr xy)) #\O)))))

      (loop for y from 0 below Y
            do (let ((line (loop for x from 0 below X
                                 collect (aref g x y))))
                 (format t "~a~%" line))))))

(defun move-seq-to (seq item)
  "Utility function for finding item within and return the sequence that starts with item"
  (cond ((null seq) nil)
        ((= (car seq) item) seq)
        (t (move-seq-to (cdr seq) item))))

(defun fully-inside? (square points xs ys)
  (loop for x in (move-seq-to xs (caar square))
        while (<= x (cadr square))
        do (loop for y in (move-seq-to ys (cdar square))
                 while (<= y (cddr square))
                 do (when (eq (gethash (cons x y) points) :outside)
                      (return-from fully-inside? nil)))
        finally (return t)))

(defun part2 (tiles)
  (let ((points (mark-positions tiles))
        (xs (sort (remove-duplicates (mapcar #'car tiles)) #'<))
        (ys (sort (remove-duplicates (mapcar #'cdr tiles)) #'<)))
    (reduce #'max (mapcar #'surface (remove-if-not (lambda (square)
                                                     (fully-inside? square points xs ys))
                                                   (gather-squares tiles))))))
