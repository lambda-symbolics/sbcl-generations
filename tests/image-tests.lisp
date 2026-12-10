(in-package #:sbcl-generations/tests)

(defun tests--image-tree (root)
  "Create a Git work tree beneath ROOT holding two image inputs and return it."
  (let ((tree (merge-pathnames "tree/" root)))
    (ensure-directories-exist tree)
    (dolist (file '(("a.lisp" "(a)") ("b.lisp" "(b)")))
      (with-open-file (stream (merge-pathnames (first file) tree)
                              :direction :output :if-exists :supersede)
        (write-string (second file) stream)))
    (dolist (arguments '(("init" "--quiet")
                         ("add" "a.lisp" "b.lisp")
                         ("-c" "user.name=test" "-c" "user.email=test@example.invalid"
                          "commit" "--quiet" "-m" "inputs")))
      (uiop:run-program (append (list "git" "-C" (namestring tree)) arguments)))
    tree))

(defun tests--image-inputs (source-root)
  "Name the test image's inputs beneath SOURCE-ROOT."
  (declare (ignore source-root))
  (list "b.lisp" "a.lisp"))

(defun tests--image-runner ()
  "Return a probe runner booting cores with this test's own runtime."
  (make-sbcl-core-probe-runner
   :command (or (uiop:getenv "SBCL_GENERATIONS_SBCL")
                (namestring sb-ext:*runtime-pathname*))))

(defun tests--image-stage (thunk)
  "Return the stage of the CHECKPOINT-ERROR THUNK signals, or NIL."
  (handler-case (progn (funcall thunk) nil)
    (checkpoint-error (condition)
      (checkpoint-error-stage condition))))

(defun tests--image-records (root)
  "Test that build records validate the source and runtime under both policies."
  (let* ((tree     (tests--image-tree root))
         (strict   (image-build-record tree :inputs #'tests--image-inputs))
         (portable (image-build-record tree :inputs        #'tests--image-inputs
                                           :runtime-policy :os-version-independent)))
    (dolist (record (list strict portable))
      (test-assert (image-build-record-p record) "The build record is valid.")
      (test-assert (equal (getf (rest record) :operating-system-version) (software-version))
                   "The record contains the actual build OS version."))
    (test-assert (eq :validation
                     (tests--image-stage
                      (lambda ()
                        (image-build-record tree :inputs         #'tests--image-inputs
                                                 :runtime-policy :unknown))))
                 "An unknown runtime policy is rejected at build time.")
    (dolist (properties '((:version 2 :runtime-policy :os-version-independent)
                          (:version 2 :runtime-policy nil)
                          (:version 3)
                          (:version 3 :runtime-policy :strict)
                          (:version 3 :runtime-policy :unknown)
                          (:version 3 :runtime-policy :os-version-independent :runtime-policy :strict)
                          (:version 4 :runtime-policy :os-version-independent)))
      (let ((fields (copy-list (rest strict))))
        (remf fields :version)
        (test-assert (not (image-build-record-p (cons (first strict) (append properties fields))))
                     (format nil "The record with protocol properties ~S is invalid." properties))))
    (dolist (record (list strict portable))
      (let ((different-release (copy-list record)))
        (setf (getf (rest different-release) :operating-system-version)
              (concatenate 'string "other-" (software-version)))
        (test-assert (eq (eq record portable)
                         (image-build-record-compatible-p different-release tree
                                                          :inputs #'tests--image-inputs))
                     "Only the portable record accepts a different OS version.")))
    (dolist (key '(:sbcl-version :operating-system :architecture))
      (let ((different-runtime (copy-list portable)))
        (setf (getf (rest different-runtime) key)
              (concatenate 'string "other-" (getf (rest portable) key)))
        (test-assert (not (image-build-record-compatible-p different-runtime tree
                                                          :inputs #'tests--image-inputs))
                     (format nil "Compatibility requires a match for ~S under the portable policy."
                             key))))
    (test-assert (equal (mapcar #'first (getf (rest strict) :source-files))
                        '("a.lisp" "b.lisp"))
                 "inputs are sorted and identified by content")
    (test-assert (getf (rest strict) :source-clean-p)
                 "a committed tree is clean")
    (let ((alias                       (make-pathname :directory '(:relative "tree") :defaults tree))
          (*default-pathname-defaults* root))
      (test-assert (image-build-record-compatible-p strict alias :inputs #'tests--image-inputs)
                   "An alias of the source root is compatible."))
    (let ((copy (merge-pathnames "copy/" root)))
      (uiop:run-program (list "git" "clone" "--quiet" (namestring tree) (namestring copy)))
      (dolist (record (list strict portable))
        (test-assert (not (image-build-record-compatible-p record copy :inputs #'tests--image-inputs))
                     "A clone with identical inputs is incompatible under both policies.")))
    (let ((properties (copy-list (rest strict))))
      (remf properties :source-root)
      (test-assert (not (image-build-record-p (cons (first strict) properties)))
                   "A build record without a source root is invalid."))
    (with-open-file (stream (merge-pathnames "b.lisp" tree)
                            :direction :output :if-exists :supersede)
      (write-string "(changed)" stream))
    (dolist (record (list strict portable))
      (test-assert (not (image-build-record-compatible-p record tree :inputs #'tests--image-inputs))
                   "An edited input invalidates the record under both policies."))
    (test-assert (null (image-current-core (merge-pathnames "missing.core" root) tree
                                           :inputs #'tests--image-inputs))
                 "a missing core is not current")
    (test-assert (eq :validation
                     (tests--image-stage
                      (lambda ()
                        (image-install tree (merge-pathnames "image.core" root)
                                       :inputs #'tests--image-inputs))))
                 "an install without a toplevel is refused")
    (test-assert (eq :save
                     (tests--image-stage
                      (lambda ()
                        (image-install tree (merge-pathnames "image.core" root)
                                       :inputs   #'tests--image-inputs
                                       :toplevel (lambda (arguments) arguments)
                                       :saver    :fresh-process
                                       :fresh-process-command
                                       (lambda (temporary)
                                         (declare (ignore temporary))
                                         (list (namestring sb-ext:*runtime-pathname*)
                                               "--non-interactive" "--no-sysinit"
                                               "--no-userinit" "--eval" "(sb-ext:exit :code 3)"))))))
                 "a failed fresh-process saver is reported"))
  nil)

(defun tests--image-install (root)
  "Test that forked savers publish and probe images under both runtime policies."
  (let ((tree (tests--image-tree root)))
    (test-assert (checkpoint-single-threaded-p)
                 "the test image is single threaded before saving an image")
    (dolist (version '(2 3))
      (let* ((core     (merge-pathnames (format nil "installed-v~D/image.core" version) root))
             (policy   (if (eql version 2) :strict :os-version-independent))
             (options  (when (eql version 3) (list :runtime-policy policy)))
             (prepared nil))
        (apply #'image-install tree core
               :inputs         #'tests--image-inputs
               :toplevel       (lambda (arguments) arguments)
               :prepare        (lambda () (setf prepared t))
               :probe-runner   (tests--image-runner)
               :probe-argument "--test-image-probe"
               options)
        (test-assert (not prepared)
                     "the parent does not run the saver's prepare hook")
        (test-assert (equal (image-current-core core tree :inputs #'tests--image-inputs) core)
                     "the installed image is current for its tree")
        (let* ((record (image-installed-record core))
               (probe  (image-probe-record record)))
          (test-assert (equal record (image-build-record tree :inputs         #'tests--image-inputs
                                                              :runtime-policy policy))
                       "The manifest contains the expected build record.")
          (test-assert (eql (getf (rest record) :version) version)
                       "The manifest and build record use the expected protocol version.")
          (test-assert (eql (getf (rest probe) :version) version)
                       "The probe response uses the expected protocol version.")
          (when (eql version 3)
            (test-assert (eq (getf (rest probe) :runtime-policy) policy)
                         "The portable probe response identifies the saved policy.")
            (test-assert (equal (getf (rest probe) :operating-system-version) (software-version))
                         "The portable probe response contains the actual build OS version."))
          (test-assert (search (generation-core-probe-output probe)
                               (core-probe-run (tests--image-runner) core
                                               (list (namestring tree) "--test-image-probe")))
                       "The installed core returns the expected probe response.")
          (test-assert (null (image-installed-record
                              core :read-function
                              (lambda (pathname)
                                (declare (ignore pathname))
                                (list :sbcl-generations-image-manifest
                                      :version (if (eql version 2) 3 2) :record record))))
                       "A manifest with a different version from the record is invalid."))))
    (with-open-file (stream (merge-pathnames "a.lisp" tree)
                            :direction :output :if-exists :supersede)
      (write-string "(edited)" stream))
    (let ((core (merge-pathnames "installed-v3/image.core" root)))
      (test-assert (null (image-current-core core tree :inputs #'tests--image-inputs))
                   "An edited tree makes the portable core stale.")
      (test-assert (eq :probe
                       (tests--image-stage
                        (lambda ()
                          (core-probe-run (tests--image-runner) core
                                          (list (namestring tree) "--test-image-probe")))))
                   "The booted portable core rejects a changed input.")))
  nil)
