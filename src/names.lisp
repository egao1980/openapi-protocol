(in-package #:openapi-protocol)

(defun lisp-name (string)
  "STRING as a Lisp name in lower case: \"listPets\" → \"list-pets\",
\"HTTPServer\" → \"http-server\", \"logout_all\" → \"logout-all\". Dots stay."
  (flet ((kind (i)
           (if (< -1 i (length string))
               (let ((c (char string i)))
                 (cond ((upper-case-p c) :upper)
                       ((lower-case-p c) :lower)
                       ((alphanumericp c) :digit)
                       ((char= c #\.) :dot)))
               nil)))
    (let ((out (make-string-output-stream))
          (gap nil)
          (any nil))
      (dotimes (i (length string))
        (let ((this (kind i)) (before (kind (1- i))) (after (kind (1+ i))))
          (cond
            ((null this) (setf gap t))
            (t
             (when (and any
                        (or gap
                            (and (eq this :upper)
                                 (or (member before '(:lower :digit))
                                     ;; HTTPServer, but not the s of PIDs
                                     (and (eq before :upper) (eq after :lower)
                                          (not (and (char= #\s (char string (1+ i)))
                                                    (not (eq :lower (kind (+ i 2)))))))))))
               (write-char #\- out))
             (write-char (char-downcase (char string i)) out)
             (setf gap nil any t)))))
      (if any (get-output-stream-string out) "x"))))

(defun %unique-name (name used)
  "NAME, or NAME-2, NAME-3 … when USED (an equal hash) has it. Marks it used."
  (loop for n from 1
        for candidate = (if (= n 1) name (format nil "~A-~D" name n))
        unless (gethash candidate used)
          return (progn (setf (gethash candidate used) t) candidate)))
