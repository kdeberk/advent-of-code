(in-package :day10)

;; Day 10: Factory
;;
;; There are a series of buttons, switches and counters.
;;
;; The button toggle the lights and increment the counters
;; A button (0, 1) would toggle the lights at positions 0 and 1, and increment the counters at 0 and 1.
;;
;; Part 1:
;: The relation between the buttons and the lights can be represented by bitmasks and the XOR operation.
;; The desired output configuration of the lights is then a number,
;;  and the goal is to apply the buttons to reduce this value to 0 in the least number of steps.
;;
;; Part 2:
;; There is a relation between the desired output of the counters and the light switches.
;; If the counter is an even number, we know that the corresponding light will be turned off: '.'
;; If the counter is an odd number, we know that the corresponding light will be turned on: '#'
;;
;; If a button is pressed twice, then the configuration of the lights will not have changed.
;;  XORing a thing twice against something else is the same thing as XORing a thing against itself and XOR the result against that something else.
;;  This is because of the associative property of XOR and the facts that (a) for every x: x XOR x = 0, and (b): for every x: x XOR 0 = x
;;
;; Once we have determined the light pattern for a desired counter state, then we can
;;  (1) determine all shortest routes to reach that pattern,
;;  (2) Subtract the necessary button presses from the desired counter state,
;;  (3) At this point, the number of remaining necessary button presses will be an even number.
;;      We can divide the remaining counter values by two and either and recurse:
;;      (i) if all counter values still have even numbers, half and recurse again, or
;;      (ii) solve that again from step 1


(defun without-wrapper (str)
  (subseq str 1 (1- (length str))))

(defun parse-line (line)
  (labels ((parse-light (seq &optional (idx 0))
             (if (null seq)
                 0
                 (+ (if (char= #\# (car seq)) (expt 2 idx) 0)
                    (parse-light (cdr seq) (1+ idx)))))
           (parse-buttons (str)
             (apply #'+ (mapcar (lambda (d)
                                  (expt 2 (parse-integer d)))
                                (str:split "," str))))
           (parse-counters (str)
             (mapcar #'parse-integer (str:split "," str))))

    (let ((lights)
          (n-lights)
          (buttons)
          (counters)
          (segments (str:split " " line)))
      (dolist (segment segments (pairlis '(:lights :buttons :counters :n-lights) (list lights buttons counters n-lights)))
        (cond ((str:starts-with-p "[" segment)
               (setf lights (parse-light (coerce (without-wrapper segment) 'list))
                     n-lights (length (without-wrapper segment))))
              ((str:starts-with-p "(" segment)
               (push (parse-buttons (without-wrapper segment)) buttons))
              ((str:starts-with-p "{" segment)
               (setf counters (parse-counters (without-wrapper segment)))))))))

(defun least-amount-of-button-presses (buttons)
  (let ((pressed (make-hash-table))
        (queue (list (list 0 buttons 0 nil))))
    (setf (gethash 0 pressed) (list (list)))
    (loop while queue
          do (destructuring-bind (cur buttons dist path) (pop queue)
               (when path
                 (push path (gethash cur pressed)))

               (when buttons
                 (setf queue (append queue
                                     (list (list (logxor (car buttons) cur)
                                                 (cdr buttons)
                                                 (1+ dist)
                                                 (cons (car buttons) path)))
                                     (list (list cur
                                                 (cdr buttons)
                                                 dist
                                                 path))))))
          finally (return (loop for pattern being the hash-keys of pressed
                                for presses being the hash-values of pressed
                                do (let ((presses (remove-duplicates presses :test #'equal)))
                                     (setf (gethash pattern pressed) presses))
                                finally (return pressed))))))

(defvar *test-input* (mapcar #'parse-line (utils:read-lines "day10_test.txt")))
(defvar *input* (mapcar #'parse-line (utils:read-lines "day10.txt")))

(defun part1 (lines)
  (loop for line in lines
        sum (let ((lights (cdr (assoc :lights line)))
                  (n-lights (cdr (assoc :n-lights line)))
                  (buttons (cdr (assoc :buttons line))))
              (let ((pressed (least-amount-of-button-presses buttons)))
                (apply #'min (mapcar #'length (gethash lights pressed)))))))



(defun odd? (n)
  (= (mod n 2) 1))

(defun bitset? (n bit)
  (let ((p (expt 2 bit)))
    (= p (logand n p))))

(defun non-negative? (n)
  (<= 0 n))

(defun halve (n)
  (/ n 2))

(defun revert-button-presses (counters buttons)
  (reduce (lambda (counters button)
            (let ((to-subtract (loop for i from 0 below (length counters)
                                     collect (if (bitset? button i) 1 0))))
              (mapcar #'- counters to-subtract)))
          buttons
          :initial-value counters))

(defun n-button-presses-for-counter (pressed counters visited)
  (let ((light-pattern (loop for counter in counters
                             for i from 0 below (length counters)
                             sum (if (odd? counter)
                                     (expt 2 i)
                                     0))))

    (or (gethash counters visited)
        (if (= 0 (apply #'+ counters))
            0
            (setf (gethash counters visited)
                  (when (gethash light-pattern pressed)
                    (reduce (lambda (acc cur)
                              (if (and acc cur)
                                  (min acc cur)
                                  (or acc cur)))
                            (mapcar (lambda (buttons)
                                      (let ((counters (revert-button-presses counters buttons)))
                                        (when (every #'non-negative? counters)
                                          (let ((half-distance (n-button-presses-for-counter pressed
                                                                                             (mapcar #'halve counters)
                                                                                             visited)))
                                            (when half-distance
                                              (+ (length buttons) (* 2 half-distance)))))))
                                    (gethash light-pattern pressed)))))))))

(defun part2 (lines)
  (loop for line in lines
        sum (let ((counters (cdr (assoc :counters line)))
                  (buttons (cdr (assoc :buttons line))))
              (let ((pressed (least-amount-of-button-presses buttons)))
                (n-button-presses-for-counter pressed counters (make-hash-table :test #'equal))))))
