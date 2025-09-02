(ql:quickload "aserve")
(load "foo.lisp")

(defpackage :server
  (:use :cl :net.aserve :foo)
  (:export :post))

(in-package :server)

(start :port 2001)

(defun get-current-date ()
  (multiple-value-bind (second minute hour day month year day-of-week dst-p time-zone)
      (get-decoded-time)
    (format nil "~a, ~2,'0d ~a ~d ~2,'0d:~2,'0d:~2,'0d EDT"
	    (nth day-of-week '("Sun" "Mon" "Tue" "Wed" "Thu" "Fri" "Sat"))
	    day
	    (nth month '("January" "February" "March" "April" "May" "June" "July" "August" "September" "October" "November" "December"))
	    year
	    hour minute second)))

(defun post (post-name)
  (flet ((get-input (prompt)
	   (format t "~a~%" prompt)
	   (read-line)))
    (with-open-file (post (format nil "tmp/posts/~a.xml" post-name) :direction :output
								     :if-exists :supersede)
      (html (:item (:title (string-capitalize (substitute #\space #\- post-name)))
		   (:link (format nil "http://localhost:2001/post?name=~a" post-name))
		   (:description (get-input "describe this post: "))
		   (:author "alex.gestwicki@gmail.com")
		   (:litag :name "pubDate" (get-current-date)))
	  post))))
