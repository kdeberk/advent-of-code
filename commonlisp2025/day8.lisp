(in-package :day8)

(defun parse-coords (line)
  (mapcar #'parse-integer (str:split "," line)))

(setf *test-input* (mapcar #'parse-coords (utils:read-lines "day8_test.txt")))
(setf *input* (mapcar #'parse-coords (utils:read-lines "day8.txt")))

;; Spent way too long implement KD tree when heap would have been ok :(

;; (defun find-median (points axis)
;;   (let ((sorted (sort (copy-seq points) #'< :key (lambda (p) (nth axis p)))))
;;     (nth (floor (/ (length points) 2)) sorted)))

;; (defun inc-axis (axis)
;;   (mod (1+ axis) 3))

;; (defun build-kd-tree (points &optional (axis 0))
;;   (cond ((null points) nil)
;;         ((= (length points) 1) (list (car points) nil nil))
;;         (t (let ((median (find-median points axis))
;;                  (left)
;;                  (right))
;;              (let ((m (nth axis median)))
;;                (dolist (p points)
;;                  (when (not (equal p median))
;;                    (let ((x (nth axis p)))
;;                      (if (<= x m)
;;                          (push p left)
;;                          (push p right)))))
;;                (list median
;;                      (build-kd-tree left (inc-axis axis))
;;                      (build-kd-tree right (inc-axis axis))))))))

;; (defun closest (a b)
;;   (cond ((null a) b)
;;         ((null b) a)
;;         ((< (car a) (car b)) a)
;;         (t b)))

;; (defun d (a b)
;;   (sqrt (+  (expt (- (nth 0 a) (nth 0 b)) 2)
;;             (expt (- (nth 1 a) (nth 1 b)) 2)
;;             (expt (- (nth 2 a) (nth 2 b)) 2))))

;; (defun find-closest-to (point tree ignore &optional (axis 0) best-found)
;;   (unless (null tree)
;;     (destructuring-bind (median left right) tree
;;       (let ((m (nth axis median))
;;             (p (nth axis point)))
;;         (let ((best-found (closest best-found
;;                                    (unless (or (equal point median) (member median ignore :test #'equal))
;;                                      (list (d median point) point median)))))
;;           (let ((best-found (closest best-found
;;                                      (if (<= p m)
;;                                          (find-closest-to point left ignore (inc-axis axis) best-found)
;;                                          (find-closest-to point right ignore (inc-axis axis) best-found)))))
;;             (closest best-found
;;                      (when (< (abs (- m p)) (car best-found))
;;                        (if (< p m)
;;                            ;; Inverted search
;;                            (find-closest-to point right ignore (inc-axis axis) best-found)
;;                            (find-closest-to point left ignore (inc-axis axis) best-found))))))))))

;; (defun find-closests (points k)
;;   (let ((tree (build-kd-tree points))
;;         (pairs)
;;         (connected-to (make-hash-table :test #'equal)))
;;     (dotimes (i k pairs)
;;       (let ((best-pair (reduce (lambda (best-pair point)
;;                                  (find-closest-to point tree (gethash point connected-to nil) 0 best-pair))
;;                                points
;;                                :initial-value nil)))
;;         (destructuring-bind (a b) (cdr best-pair)
;;           (push b (gethash a connected-to nil))
;;           (push a (gethash b connected-to nil))
;;           (push best-pair pairs))))))

;; (defun group-all-nodes (cur id group-ids groups connections)
;;   (unless (gethash cur group-ids)
;;     (setf (gethash cur group-ids) id)
;;     (incf (gethash id groups 0))
;;     (dolist (neigbor (gethash cur connections))
;;       (group-all-nodes neigbor id group-ids groups connections))))

;; (defun group-circuits (nodes pairs)
;;   (let ((connections (make-hash-table :test #'equal)))
;;     (dolist (pair pairs)
;;       (destructuring-bind (dist a b) pair
;;         (declare (ignore dist))
;;         (push a (gethash b connections nil))
;;         (push b (gethash a connections nil))))

;;     (let ((count 1)
;;           (group-ids (make-hash-table :test #'equal))
;;           (groups (make-hash-table)))
;;       (dolist (node nodes group-ids)
;;         (unless (gethash node group-ids)
;;           (let ((group-id (incf count)))
;;             (group-all-nodes node group-id group-ids groups connections)))))))


(defun all-distances (points)
  (cond ((null points) nil)
        (t (let ((x (car points)))
             (nconc (mapcar (lambda (y) (list (d x y) x y))
                            (cdr points))
                    (all-distances (cdr points)))))))

(defun heap-swap (heap idx jdx)
  ;;(format t "swapping ~a ~a ~a ~a~%" idx (car (aref heap idx)) jdx (car (aref heap jdx)))
  (let ((tmp (aref heap idx)))
    (setf (aref heap idx) (aref heap jdx)
          (aref heap jdx) tmp))
  heap)

(defun heap-move-down (heap idx &key key)
;;  (format t "heap-move-down ~a~%" idx)
  (let ((c1 (+ (* 2 idx) 1))
        (c2 (+ (* 2 idx) 2)))
    (cond ((<= (length heap) c1)
           heap)
          ((< c2 (length heap))
           ;; Need to compare both
           (let ((best (if (< (funcall key (aref heap c1)) (funcall key (aref heap c2)))
                           c1
                           c2)))
             (if (< (funcall key (aref heap best)) (funcall key (aref heap idx)))
                 (heap-move-down (heap-swap heap best idx) best :key key)
                 heap)))
          ((< (funcall key (aref heap c1)) (funcall key (aref heap idx)))
           (heap-move-down (heap-swap heap c1 idx) c1 :key key))
          ;; ((<= (length heap) c2)
          ;;  heap)
          ;; ((< (funcall key (aref heap c2)) (funcall key (aref heap idx)))
          ;;  (heapify-down (heap-swap heap c2 idx) c2 :key key))
          (t
           heap))))

(defun heap-pop (heap)
  (when (< 0 (length heap))
    (let ((min (aref heap 0)))
      (let ((heap (adjust-array (heap-swap heap 0 (1- (length heap)))
                                (1- (length heap)))))
        (heap-move-down heap 0 :key #'car)
        (list heap min)))))

(defun make-min-heap (distances)
  (let ((heap (make-array (length distances) :initial-contents distances)))
    (loop for idx from (floor (/ (1- (length heap)) 2)) downto 0
          do (heap-move-down heap idx :key #'car))
    heap))

(defun heap-n-pop (heap n)
  (loop for i from 0 below n
        collect (destructuring-bind (h min) (heap-pop heap)
                  (setf heap h)
                  min)))

(defun leader (a b) (if (< (car a) (car b)) a b))

(defun loser (a b) (if (< (car a) (car b)) b a))

(defun connect-n-closests-nodes (nodes &optional n)
  (let ((heap (make-min-heap (all-distances nodes)))
        (node-to-leader (make-hash-table :test #'equal))
        (leader-to-nodes (make-hash-table :test #'equal)))
    (labels ((connect-nodes (a b)
               (let ((leader-a (gethash a node-to-leader a))
                     (leader-b (gethash b node-to-leader b)))
                 (unless (equal leader-a leader-b)
                   (let ((leader (leader leader-a leader-b))
                         (loser (loser leader-a leader-b)))
                     (setf (gethash a node-to-leader) leader
                           (gethash b node-to-leader) leader)
                     (dolist (node (gethash loser leader-to-nodes))
                       (setf (gethash node node-to-leader) leader)
                       (push node (gethash leader leader-to-nodes)))
                     (remhash loser leader-to-nodes))))))
      (dolist (n nodes)
        (setf (gethash n node-to-leader) n
              (gethash n leader-to-nodes) (list n)))

      (if n
          (dotimes (i n leader-to-nodes)
            (destructuring-bind (h (d a b)) (heap-pop heap)
              (declare (ignore d))
              ;; Store modified heap
              (setf heap h)
              (connect-nodes a b)))
          (loop do
            (destructuring-bind (h (d a b)) (heap-pop heap)
              (declare (ignore d))
              ;; Store modified heap
              (setf heap h)
              (connect-nodes a b)
              (when (= (hash-table-count leader-to-nodes) 1)
                (return (list a b)))))))))

(defun part1 (input n)
  (let ((circuits (connect-n-closests-nodes input n)))
    (apply #'* (subseq (sort (loop for v being the hash-values of circuits
                                   collect (length v))
                             #'>)
                       0 3))))

(defun part2 (input)
  (destructuring-bind (a b) (connect-n-closests-nodes input)
    (* (car a) (car b))))


;; (defun make-circuits ()
;;   (list (make-hash-table :test #'equal)
;;         (make-hash-table)))

;; (defun connect-nodes ())


;; TODO: with 4000 we get close to finding the last two points]
