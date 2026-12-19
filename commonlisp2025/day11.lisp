(in-package :day11)

(defun parse-lines (lines)
  (let ((src-to-dst (make-hash-table :test #'equal))
        (dst-to-src (make-hash-table :test #'equal)))
    (dolist (line lines (list src-to-dst dst-to-src))
      (destructuring-bind (device outputs) (str:split ": " line)
        (dolist (output (str:split " " outputs))
          (push output (gethash device src-to-dst))
          (push device (gethash output dst-to-src)))))))

(defun gather-key-vals (h)
  (loop for k being the hash-keys of h
        for v being the hash-values of h
        collect (cons k v)))


(defvar *test-input* (parse-lines (utils:read-lines "day11_test.txt")))
(defvar *input* (parse-lines (utils:read-lines "day11.txt")))

(defun count-paths (input src dst)
  (destructuring-bind (src-to-dst dst-to-src) input
    (let ((counts (make-hash-table :test #'equal))
          (queue (gethash src src-to-dst)))

      (setf (gethash src counts) 1)

      (loop while queue
            do (let ((cur (pop queue)))
                 (let ((new-count (apply #'+ (mapcar (lambda (src)
                                                       (gethash src counts 0))
                                                     (gethash cur dst-to-src))))
                       (cur-count (gethash cur counts)))
                   ;; (format t "~a ~a ~a srcs: ~a~%" new-count cur-count cur (mapcar (lambda (src)
                   ;;                                                                   (gethash src counts 0))
                   ;;                                                                 (gethash cur dst-to-src)))
                   (when (or (null cur-count) (< cur-count new-count))
                     (setf (gethash cur counts) new-count
                           queue (append queue (gethash cur src-to-dst))))))
            finally (return (gethash dst counts 0))))))


(defun part1 (input)
  (count-paths input "you" "out"))

(defvar *test-input2* (parse-lines (utils:read-lines "day11_test2.txt")))

(defun part2 (input)
  (+ (* (count-paths input "svr" "dac")
        (count-paths input "dac" "fft")
        (count-paths input "fft" "out"))
     (* (count-paths input "svr" "fft")
        (count-paths input "fft" "dac")
        (count-paths input "dac" "out"))))
