(defpackage :autonomous-drone
  (:use :cl))

(in-package :autonomous-drone)

(defparameter *gravity* 10)

(defun level-two (in-filename out-filename)
  (let ((data (read-level-one-data in-filename)))
    (write-level-one (mapcar #'drone-flight-accel data) out-filename)))

(defun drone-flight-accel (accel)
  (let ((height 0)
        (velocity 0))
    (loop for x in accel
          do (progn
               (setf velocity (- (+ velocity x) *gravity*))
               (setf height (max 0 (+ height velocity))))
          finally (return height))))

(defun level-one (in-filename out-filename)
  (let ((data (read-level-one-data in-filename)))
    (write-level-one (mapcar #'drone-flight data) out-filename)))

(defun drone-flight (velocity)
  (let ((height 0))
    (loop for x in velocity
          do (setf height (max 0 (+ height x)))
          finally (return height))))

(defun write-level-one (data out-filename)
  (with-open-file (out out-filename :direction :output :if-exists :supersede)
    (dolist (x data)
      (format out "~d~%" x))))
  

(defun read-level-one-data (filename)
  (let* ((data '())
         (in (open filename))
         (lines (parse-integer (read-line in))))
    (setf data
          (loop repeat lines
                collect (str:split " " (read-line in) :omit-nulls t)))
    (close in)
    (mapcar #'(lambda (line) (mapcar #'parse-integer line)) data)))
