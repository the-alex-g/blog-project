(ql:quickload "aserve")
(load "foo.lisp")

(defpackage :server
  (:use :cl :net.aserve :foo)
  (:export :post :generate-rss :launch))

(in-package :server)

(defun get-current-date ()
  (multiple-value-bind (second minute hour day month year day-of-week)
      (get-decoded-time)
    (format nil "~a, ~2,'0d ~a ~d ~2,'0d:~2,'0d:~2,'0d EDT"
	    (nth day-of-week '("Sun" "Mon" "Tue" "Wed" "Thu" "Fri" "Sat"))
	    day
	    (nth month '("January" "February" "March" "April" "May" "June" "July" "August" "September" "October" "November" "December"))
	    year
	    hour minute second)))

(defun title-case (string)
  (string-capitalize (substitute #\space #\- string)))

(defun generate-xml (post-name stream)
  (flet ((get-input (prompt)
	   (format t "~a~%" prompt)
	   (read-line)))
    (html (:item (:title (title-case post-name))
		 (:link (format nil "http://localhost:2001/posts?name=~a" post-name))
		 (:description (get-input "describe this post: "))
		 (:author "alex.gestwicki@gmail.com")
		 (:litag :name "pubDate" (get-current-date)))
	  stream)))

(defun read-contents (file-stream &key html-newline-p)
  (apply #'concatenate 'string (loop for line = (read-line file-stream nil)
				     while line collect (format nil "~:[~a~%~;<br>~]"
								(and html-newline-p (string= line ""))
								line))))

(defun generate-html (post-name stream)
  (with-open-file (source (format nil "src/posts/~a.txt" post-name))
    (html (:html (:head (:title (title-case post-name)))
		 (:body (:div (read-contents source :html-newline-p t))
			(:a :href "http://localhost:2001/posts" "back to post list")))
	  stream)))

(defun post (post-name)
  (with-open-file (xml (make-pathname :type "xml" :name post-name :defaults #p"tmp/posts/")
		       :direction :output :if-exists :supersede)
    (generate-xml post-name xml))
  (let ((html-path (make-pathname :type "html" :name post-name :defaults #p"tmp/posts/")))
    (with-open-file (html html-path :direction :output :if-exists :supersede)
      (generate-html post-name html))
    (publish-file :path (format nil "/~a.html" post-name) :file html-path)))

(defun component-present-p (value)
  (and value (not (eql value :unspecified))))

(defun directory-pathname-p (pathname)
  (and (not (component-present-p (pathname-name pathname)))
       (not (component-present-p (pathname-type pathname)))
       pathname))

(defun pathname-as-directory (name)
  (let ((pathname (pathname name)))
    (when (wild-pathname-p pathname)
      (error "Can't reliably convert wild pathnames."))
    (if (not (directory-pathname-p name))
	(make-pathname
	 :directory (append (or (pathname-directory pathname) (list :relative))
			    (list (file-namestring pathname)))
	 :name nil :type nil :defaults pathname)
	pathname)))

(defun directory-wildcard (dirname type)
  (make-pathname :name :wild :type type :defaults (pathname-as-directory dirname)))

(defun list-directory (dirname &key (type #-clisp :wild #+clisp nil))
  (when (wild-pathname-p dirname)
    (error "Can only list concrete directory names"))
  (directory (directory-wildcard dirname type)))

(defun generate-rss (&optional stream)
  (html (:channel (:title "Alex Gestwicki's Blog?")
		  (:link "https://localhost:2001")
		  (:description "A server with fun times and good haves.")
		  (apply #'concatenate 'string
			 (loop for xml-file-path in (list-directory #p"tmp/posts/" :type "xml")
			       collect (with-open-file (xml-file xml-file-path)
					 (read-contents xml-file)))))
	stream))

(defun fetch-post (name &optional stream)
  (with-open-file (post (make-pathname :type "html" :name name :defaults "tmp/posts/"))
    (format stream (read-contents post))))

(defun fetch-post-list (&optional stream)
  (html (:html (:head (:title "Alex G's Server")
		      (:body (apply #'concatenate 'string
				    (loop for html-file-path in (list-directory #p"tmp/posts/"
										:type "html")
					  collect (html (:a
							 :href (format nil "posts?name=~a"
								       (pathname-name html-file-path))
							 (pathname-name html-file-path))))))))
	stream))

(defun posts (request entity)
  (with-http-response (request entity :content-type "text/html")
    (with-http-body (request entity)
      (let ((post-name (cdr (assoc "name" (request-query request) :test #'string=))))
	(if post-name
	    (fetch-post post-name (request-reply-stream request))
	    (fetch-post-list (request-reply-stream request)))))))

(defun launch ()
  (start :port 2001)
  (publish :path "/rss" :function (lambda (request entity)
				    (with-http-response (request entity :content-type "text/xml")
				      (with-http-body (request entity)
					(generate-rss (request-reply-stream request))))))
  (publish :path "/posts" :function #'posts))

(launch)
