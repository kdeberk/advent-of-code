(in-package #:test)

(defmacro run-tests (&body tests)
  `(let ((errors))
     (dolist (result (list ,@tests))
       (destructuring-bind (&key success error &allow-other-keys) result
         (when (not success)
           (format t "pushing ~a~%" error)
           (push error errors))))

     (if (not errors)
         (progn
           (format t "All tests passed~%")
           :success)
         (progn
           (format t "~a tests failed: ~a~%" (length errors) errors)
           (dolist (err errors)
             (format t "  ~a~%" err))
           :failed))))


(defun expect-equal (expected value)
  (if (equal expected value)
      (list :success t)
      (list :success nil :error (format nil "Expected ~a to equal ~a" expected value))))
