(in-package #:sbcl-generations)

;;;; -- Prebuilt Images --

;;; A prebuilt image is a core saved from a process that loaded a source tree,
;;; installed beside a manifest that names exactly which source files and which
;;; runtime it was built from. A host boots it instead of loading the tree when
;;; that record still matches, and the core proves it is the image the record
;;; describes by answering a probe before it is installed.

(defparameter *image-probe-argument*
  "--sbcl-generations-internal-image-probe"
  "The private argument an image answers with its build identity.

A probe passes the source root first and this argument second, so the image can
check its record against the tree before answering.")

(defvar *image-build-record* nil
  "The build record embedded in a saved image, or NIL in any other process.")

(defvar *image-inputs-function* nil
  "The function naming a saved image's source inputs, used to answer a probe.")

(defvar *image-toplevel-function* nil
  "The host entry point a saved image runs when it is booted normally.")

(defvar *image-saved-probe-argument* nil
  "The probe argument a saved image answers, chosen when it was saved.")

(defun image--inputs (source-root inputs)
  "Return the sorted relative input pathnames INPUTS names beneath SOURCE-ROOT."
  (let ((pathnames (funcall inputs source-root)))
    (unless (and (consp pathnames)
                 (every (lambda (pathname) (and (stringp pathname) (plusp (length pathname))))
                        pathnames))
      (generations--fail :source   "The image inputs must be a non-empty list of strings."
                         :pathname source-root))
    (sort (remove-duplicates (copy-list pathnames) :test #'string=) #'string<)))

(defun image-build-record (source-root &key inputs (runtime-policy :strict))
  "Return the source and build runtime identity of an image of SOURCE-ROOT.

The record contains the canonical source root. INPUTS takes that root and returns
relative pathnames. The record identifies the current bytes of each input by hash.
RUNTIME-POLICY is :STRICT or :OS-VERSION-INDEPENDENT. Both policies record the OS
version of the builder. :OS-VERSION-INDEPENDENT omits the OS-version comparison."
  (let* ((version   (case runtime-policy
                      (:strict
                       2)
                      (:os-version-independent
                       3)
                      (otherwise
                       (generations--fail :validation
                                          (format nil "Unknown image runtime policy ~S."
                                                  runtime-policy)))))
         (source    (make-source-provenance (uiop:ensure-directory-pathname source-root)))
         (root      (source-root source))
         (pathnames (image--inputs root inputs)))
    (append
     (list :sbcl-generations-image
           :version        version
           :source-root    (uiop:native-namestring root)
           :source-commit  (source-revision source)
           :source-clean-p (source-clean-p source :paths pathnames)
           :source-files   (source-file-identities source pathnames))
     (generation--runtime-properties)
     (when (eq runtime-policy :os-version-independent)
       (list :runtime-policy runtime-policy)))))

(defun image--source-files-p (value)
  "Return true when VALUE is a non-empty list of unique (PATHNAME BLOB) string pairs."
  (and (consp value)
       (handler-case (list-length value) (type-error () nil))
       (every (lambda (entry)
                (and (consp entry)
                     (eql (handler-case (list-length entry) (type-error () nil)) 2)
                     (stringp (first entry)) (plusp (length (first entry)))
                     (stringp (second entry)) (plusp (length (second entry)))))
              value)
       (= (length value) (length (remove-duplicates value :key #'first :test #'string=)))))

(defun image--source-root-p (value)
  "Return true if VALUE is the native namestring of an absolute directory pathname."
  (and (stringp value)
       (plusp (length value))
       (handler-case
           (let ((pathname (uiop:parse-native-namestring value)))
             (and (uiop:absolute-pathname-p pathname)
                  (uiop:directory-pathname-p pathname)
                  (not (wild-pathname-p pathname))))
         (error () nil))))

(defun image--properties-p (value)
  "Return true if VALUE is a proper plist with unique keyword keys."
  (and (handler-case (evenp (list-length value)) (type-error () nil))
       (let ((keys (loop for (key nil) on value by #'generations--plist-next collect key)))
         (and (every #'keywordp keys)
              (= (length keys) (length (remove-duplicates keys)))))))

(defun image-build-record-p (value)
  "Return true if VALUE is a complete image build record."
  (not (null
        (and (consp value)
             (eq (first value) :sbcl-generations-image)
             (image--properties-p (rest value))
             (let ((properties (rest value)))
               (and (case (getf properties :version)
                       (2
                        (not (get-properties properties '(:runtime-policy))))
                       (3
                        (eq (getf properties :runtime-policy) :os-version-independent)))
                    (image--source-root-p (getf properties :source-root))
                    (let ((commit (getf properties :source-commit)))
                      (and (stringp commit) (plusp (length commit))))
                    (typep (getf properties :source-clean-p) 'boolean)
                    (image--source-files-p (getf properties :source-files))
                    (loop for (key nil) on (generation--runtime-properties)
                            by #'generations--plist-next
                          always (stringp (getf properties key)))))))))

(defun image-build-record-compatible-p (record source-root &key inputs)
  "Return true if the canonical source root, inputs and runtime match RECORD.

Use the runtime policy stored in RECORD."
  (and (image-build-record-p record)
       (handler-case
           (let* ((properties (rest record))
                  (source     (make-source-provenance (uiop:ensure-directory-pathname source-root)))
                  (root       (source-root source))
                  (files      (getf properties :source-files))
                  (paths      (mapcar #'first files)))
             (and (string= (getf properties :source-root) (uiop:native-namestring root))
                  (loop for (key value) on (generation--runtime-properties)
                          by #'generations--plist-next
                          always (or (and (eq key :operating-system-version)
                                          (eq (getf properties :runtime-policy)
                                              :os-version-independent))
                                     (equal (getf properties key) value)))
                  (equal paths (image--inputs root inputs))
                  (equal files (source-file-identities source paths))))
         (error ()
           nil))))

(defun image-probe-record (record)
  "Return the probe response for the build record RECORD."
  (unless (image-build-record-p record)
    (generations--fail :probe "Invalid image build record."))
  (let* ((properties (rest record))
         (version    (getf properties :version)))
    (append (list :sbcl-generations-image-probe
                  :version       version
                  :source-root   (getf properties :source-root)
                  :source-commit (getf properties :source-commit)
                  :source-files  (getf properties :source-files))
            (when (eql version 3)
              (list :runtime-policy           (getf properties :runtime-policy)
                    :operating-system-version (getf properties :operating-system-version))))))

(defun image-manifest-pathname (core-pathname)
  "Return the manifest pathname beside an installed image CORE-PATHNAME."
  (merge-pathnames "manifest.sexp" core-pathname))

(defun image-installed-record (core-pathname &key (read-function #'store--read-form))
  "Return the build record of the image installed at CORE-PATHNAME, or NIL.

The manifest is read with READ-FUNCTION, which takes a pathname and returns its
single form; NIL is returned for a missing or malformed manifest."
  (handler-case
      (let ((manifest (image-manifest-pathname core-pathname)))
        (when (probe-file manifest)
          (let ((form (funcall read-function manifest)))
            (when (and (consp form)
                       (eq (first form) :sbcl-generations-image-manifest)
                       (image--properties-p (rest form))
                       (not (get-properties (rest form) '(:runtime-policy))))
              (let ((record (getf (rest form) :record)))
                (and (image-build-record-p record)
                     (eql (getf (rest form) :version) (getf (rest record) :version))
                     record))))))
    (error ()
      nil)))

(defun image-current-core (core-pathname source-root
                           &key inputs (read-function #'store--read-form))
  "Return CORE-PATHNAME when its installed image matches SOURCE-ROOT, else NIL.

The manifest carries the record the core embeds, so the comparison needs no boot."
  (and (probe-file core-pathname)
       (image-build-record-compatible-p
        (image-installed-record core-pathname :read-function read-function)
        source-root
        :inputs inputs)
       core-pathname))

(defun image-running-build-record ()
  "Return the build record embedded in this process's image, or NIL."
  *image-build-record*)

(defun image-save (pathname record
                   &key inputs toplevel prepare (probe-argument *image-probe-argument*))
  "Save this process as the image RECORD describes at PATHNAME and exit.

INPUTS answers later probes, which pass PROBE-ARGUMENT after the source root.
TOPLEVEL receives the command-line arguments when the image is booted normally,
and PREPARE runs first so the host can clear process-specific state. This never
returns; a failure exits with status 1."
  (handler-case
      (progn
        (unless (image-build-record-p record)
          (generations--fail :save "Invalid image build record."))
        (setf *image-build-record* record
              *image-inputs-function* inputs
              *image-toplevel-function* toplevel
              *image-saved-probe-argument* probe-argument
              *checkpoint-in-progress-p* nil
              *checkpoint-core-probe-record* nil)
        (when prepare
          (funcall prepare))
        (sb-ext:gc :full t)
        (sb-ext:save-lisp-and-die (namestring pathname)
                                  :toplevel    #'image--toplevel
                                  :executable  nil
                                  :purify      nil
                                  :compression nil))
    (error ()
      (sb-ext:exit :code 1 :abort t)))
  nil)

(defun image--toplevel ()
  "Answer a probe, or run the host entry point, in a booted image."
  (sb-ext:disable-debugger)
  (let ((arguments (uiop:command-line-arguments)))
    (if (and (= (length arguments) 2)
             (string= (second arguments) *image-saved-probe-argument*))
        (if (image-build-record-compatible-p *image-build-record* (first arguments)
                                             :inputs *image-inputs-function*)
            (progn
              (write-string (generation-core-probe-output
                             (image-probe-record *image-build-record*))
                            *standard-output*)
              (finish-output *standard-output*))
            (progn
              (format *error-output* "This image does not match the source at ~A.~%"
                      (first arguments))
              (sb-ext:exit :code 1 :abort t)))
        (funcall *image-toplevel-function* arguments)))
  nil)

(defun image-install (source-root core-pathname
                      &key inputs toplevel prepare (saver :automatic) (runtime-policy :strict)
                           fresh-process-command probe-runner
                           (probe-argument *image-probe-argument*)
                           (publish-function #'image--publish-core)
                           (write-function #'store--write-form))
  "Build, probe, and atomically install an image of SOURCE-ROOT at CORE-PATHNAME.

With SAVER :AUTOMATIC, save by fork if the host supports fork. Saving by fork
requires one live Lisp thread. Otherwise, or with SAVER :FRESH-PROCESS, run
the argv returned by FRESH-PROCESS-COMMAND for the temporary core pathname.
That process must call IMAGE-SAVE with the same PROBE-ARGUMENT and a build
record made with the same RUNTIME-POLICY. The policy defaults to :STRICT.
Boot the saved core through PROBE-RUNNER and require the expected probe response.
If the inputs are unchanged, install the core with PUBLISH-FUNCTION and write
the manifest with WRITE-FUNCTION. INPUTS, TOPLEVEL and PREPARE are as for
IMAGE-SAVE. Failures signal CHECKPOINT-ERROR. Return CORE-PATHNAME."
  (let* ((source-root   (uiop:ensure-directory-pathname source-root))
         (core-pathname (pathname core-pathname))
         (temporary     (make-pathname :name     (format nil ".~A.~D" (pathname-name core-pathname)
                                                         (sb-posix:getpid))
                                       :type     "core"
                                       :defaults core-pathname))
         (record        (image-build-record source-root :inputs         inputs
                                                        :runtime-policy runtime-policy))
         (fork-p        (and (eq saver :automatic) (image--fork-available-p))))
    (unless (functionp toplevel)
      (generations--fail :validation "An image needs a TOPLEVEL function."))
    (unless (member saver '(:automatic :fresh-process))
      (generations--fail :validation (format nil "Unknown image saver ~S." saver)))
    (unless (or fork-p fresh-process-command)
      (generations--fail :validation "This host needs a fresh-process image saver command."))
    (when (and fork-p (not (checkpoint-single-threaded-p)))
      (generations--fail :fork     "Saving an image by fork requires one live Lisp thread."
                         :pathname core-pathname))
    (ensure-directories-exist core-pathname)
    (when (probe-file temporary)
      (delete-file temporary))
    (finish-output *standard-output*)
    (finish-output *error-output*)
    (unwind-protect
         (progn
           (unless (and (if fork-p
                            (image--fork-save (lambda ()
                                                (image-save temporary record
                                                            :inputs         inputs
                                                            :toplevel       toplevel
                                                            :prepare        prepare
                                                            :probe-argument probe-argument))
                                              temporary)
                            (image--run-saver (funcall fresh-process-command temporary)
                                              temporary))
                        (probe-file temporary))
             (generations--fail :save "The image saver produced no core." :pathname temporary))
           (image--probe temporary
                         :source-root    source-root
                         :record         record
                         :runner         (or probe-runner (make-sbcl-core-probe-runner))
                         :probe-argument probe-argument)
           (unless (equal record (image-build-record source-root :inputs         inputs
                                                                 :runtime-policy runtime-policy))
             (generations--fail :source   "The image inputs changed while it was built."
                                :pathname source-root))
           (handler-case
               (progn
                 (funcall publish-function temporary core-pathname)
                 (funcall write-function
                          (image-manifest-pathname core-pathname)
                          (list :sbcl-generations-image-manifest
                                :version (getf (rest record) :version)
                                :core     (namestring core-pathname)
                                :built-at (get-universal-time)
                                :record   record)))
             (error (condition)
               (generations--fail :publish
                                  (format nil "Could not install the image: ~A" condition)
                                  :pathname core-pathname
                                  :cause    condition))))
      (when (probe-file temporary)
        (delete-file temporary)))
    core-pathname))

(defun image--publish-core (temporary core-pathname)
  "Move TEMPORARY over CORE-PATHNAME by rename."
  (uiop:rename-file-overwriting-target temporary core-pathname))

(defun image--run-saver (command temporary)
  "Run the fresh-process saver COMMAND and return true when it exited successfully."
  (handler-case
      (zerop (nth-value 2 (uiop:run-program command
                                            :input               nil
                                            :output              *standard-output*
                                            :error-output        *error-output*
                                            :ignore-error-status t)))
    (error (condition)
      (generations--fail :save     (format nil "Could not run the image saver: ~A" condition)
                         :pathname temporary
                         :cause    condition))))

(defun image--probe (temporary &key source-root record runner probe-argument)
  "Boot TEMPORARY through RUNNER with PROBE-ARGUMENT and require RECORD's exact answer."
  (let ((actual (handler-case
                    (core-probe-run runner temporary
                                    (list (namestring source-root) probe-argument))
                  (checkpoint-error (condition)
                    (error condition))
                  (error (condition)
                    (generations--fail :probe "The image probe failed unexpectedly."
                                       :pathname temporary :cause condition)))))
    (unless (and (stringp actual)
                 (string= actual (generation-core-probe-output (image-probe-record record))))
      (generations--fail :probe    "The saved image reported the wrong identity."
                         :pathname temporary)))
  nil)

(defun image--fork-available-p ()
  "Return true when this host can save an image from a forked child."
  #+win32 nil
  #-win32 t)

(defun image--fork-save (child-function temporary)
  "Run CHILD-FUNCTION in a forked child and return true when it exited successfully."
  #+win32
  (declare (ignore child-function))
  #+win32
  (generations--fail :fork "This host cannot fork an image saver." :pathname temporary)
  #-win32
  (let ((pid (handler-case (sb-posix:fork)
               (error (condition)
                 (generations--fail :fork
                                    (format nil "Could not fork the image saver: ~A" condition)
                                    :pathname temporary
                                    :cause    condition)))))
    (if (zerop pid)
        (progn
          (funcall child-function)
          (sb-ext:exit :code 1 :abort t))
        (multiple-value-bind (waited status)
            (handler-case (sb-posix:waitpid pid 0)
              (error (condition)
                (generations--fail :save
                                   (format nil "Could not wait for the image saver: ~A"
                                           condition)
                                   :pathname temporary
                                   :cause    condition)))
          (and (= waited pid)
               (sb-posix:wifexited status)
               (zerop (sb-posix:wexitstatus status))
               t)))))
