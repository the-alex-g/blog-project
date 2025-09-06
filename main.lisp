(ql:quickload "aserve")
(load "foo.lisp")

(defpackage :server
  (:use :cl :net.aserve :foo)
  (:export :post :generate-rss :launch))

(in-package :server)

(defparameter *save-file-path* "published-posts.lisp")
(defparameter *outdated-memos* nil)

(defun get-current-date ()
  (multiple-value-list (get-decoded-time)))

(defun format-date (date &key (include-tod t))
  (format nil "~a, ~2,'0d ~a ~d ~:[~;~2,'0d:~2,'0d:~2,'0d EDT~]"
	  (nth (seventh date) '("Sun" "Mon" "Tue" "Wed" "Thu" "Fri" "Sat"))
	  (fourth date)
	  (nth (fifth date) '("January" "February" "March" "April" "May" "June"
			      "July" "August" "September" "October" "November" "December"))
	  (sixth date) include-tod
	  (third date) (second date) (first date)))

(defun title-case (string)
  (string-capitalize (substitute #\space #\- string)))

(defun get-input (prompt)
  (format t "~a~%" prompt)
  (read-line))

(defmacro with-save-file-open ((var-name &rest flags) &body body)
  `(with-open-file (,var-name *save-file-path* ,@flags)
     (when ,var-name
       ,@body)))

(defmacro define-memoized-function (function-name (&rest args) &body body)
  (let ((storage (gensym))
	(key-args (loop for arg in args
			if (eq (char (symbol-name arg) 0) #\&)
			  return key-args
			else
			  collect arg into key-args
			finally (return key-args))))
    (if args
	`(let ((,storage (make-hash-table :test #'equal)))
	   (defun ,function-name ,args
	     (when (member ',function-name *outdated-memos*)
	       (format t "memos for ~a outdated, clearing cache~%" ',function-name)
	       (setf ,storage (make-hash-table :test #'equal))
	       (setf *outdated-memos* (remove ',function-name *outdated-memos*)))
	     (or (gethash (list ,@key-args) ,storage)
		 (setf (gethash (list ,@key-args) ,storage)
		       (progn (format t "calculating new value for ~a~%" ',function-name)
			      ,@body)))))
	`(let (,storage)
	   (defun ,function-name ()
	     (when (member ',function-name *outdated-memos*)
	       (format t "memos for ~a outdated, clearing cache~%" ',function-name)
	       (setf ,storage nil)
	       (setf *outdated-memos* (remove ',function-name *outdated-memos*)))
	     (or ,storage (setf ,storage
				(progn (format t "calculating new value for ~a~%" ',function-name)
				       ,@body))))))))

(defun make-memos-outdated (&rest function-names)
  (setf *outdated-memos* (append function-names *outdated-memos*)))

(defmacro define-post-accessor (accessor-name field-name)
  `(define-memoized-function ,accessor-name (post-name)
     (with-save-file-open (save-file :if-does-not-exist nil)
       (cdr (assoc ,field-name (cdr (assoc post-name (read save-file) :test #'string=)))))))

(define-post-accessor get-post-description :description)
(define-post-accessor get-post-date :date)

(defun read-contents (file-stream &key html-newline-p)
  (apply #'concatenate 'string (loop for line = (read-line file-stream nil)
				     while line collect (format nil "~:[~a~%~;<br>~]"
								(and html-newline-p (string= line ""))
								line))))

(defun post (post-name)
  (let ((save-data (cons (cons post-name
			       (list (cons :date (get-current-date))
				     (cons :description (get-input "describe this post:"))))
			 (with-save-file-open (save-file :if-does-not-exist nil)
			   (read save-file)))))
    (with-save-file-open (save-file :direction :output :if-exists :supersede)
      (make-memos-outdated 'get-post-list 'generate-post-list 'generate-rss)
      (prin1 save-data save-file))))

(define-memoized-function get-post-list ()
    (with-save-file-open (save-file :if-does-not-exist nil)
      (loop for post in (read save-file)
	    collect (car post))))

(define-memoized-function generate-xml (post-name)
  (html (:item (:title (title-case post-name))
	       (:link (format nil "http://localhost:2001/posts?name=~a" post-name))
	       (:description (get-post-description post-name))
	       (:author "alex.gestwicki@gmail.com")
	       (:litag :name "pubDate" (format-date (get-post-date post-name))))))

(define-memoized-function generate-html (post-name)
    (with-open-file (source (format nil "src/posts/~a.txt" post-name))
      (html (:html (:head (:title (title-case post-name)))
		   (:body (:h1 (title-case post-name))
			  (:p (:i "published " (format-date (get-post-date post-name)
							    :include-tod nil)))
			  (:div (read-contents source :html-newline-p t))
			  (:a :href "http://localhost:2001/posts" "back to post list"))))))

(define-memoized-function generate-rss ()
  (html (:channel (:title "Alex Gestwicki's Blog?")
		  (:link "http://localhost:2001")
		  (:description "A server with fun times and good haves.")
		  (apply #'concatenate 'string
			 (loop for post-name in (get-post-list)
			       collect (generate-xml post-name))))))

(define-memoized-function generate-post-list ()
  (html (:html (:head (:title "Alex G's Server"))
	    (:body (:h1 "Alex G's Server")
		   (:p "These are his available posts:")
		   (apply #'concatenate 'string
			  (loop for post-name in (get-post-list)
				collect (html (:a :href (format nil "posts?name=~a" post-name)
						  (format nil "~a (~a)" (title-case post-name)
							  (format-date (get-post-date post-name)
								       :include-tod nil))))
				collect (html (:br))))
		   (:a :href "http://localhost:2001/rss" "RSS feed")))))

(defun posts (request entity)
  (with-http-response (request entity :content-type "text/html")
    (with-http-body (request entity)
      (let ((post-name (cdr (assoc "name" (request-query request) :test #'string=))))
	(princ (if post-name
		   (generate-html post-name)
		   (generate-post-list))
	       (request-reply-stream request))))))

(defun launch ()
  (start :port 2001)
  (publish :path "/rss" :function (lambda (request entity)
				    (with-http-response (request entity :content-type "text/xml")
				      (with-http-body (request entity)
					(princ (generate-rss) (request-reply-stream request))))))
  (publish :path "/posts" :function #'posts))

(launch)
