(in-package #:sbcl-generations/tests)

(defun tests--store (root &rest arguments)
  "Return a generation store beneath ROOT."
  (apply #'make-generation-store
         :root             (merge-pathnames "generations/" root)
         :current-pathname (merge-pathnames "current.sexp" root)
         :core-name        "image.core"
         arguments))

(defun tests--publish-fake (store identifier &key (created-at 100)
                                                  (bytes (* 2 1024 1024))
                                                  metadata)
  "Write a complete ready generation directory without checkpointing.

The core is a placeholder, so this exercises the manifest, listing, selection,
and compatibility paths without spending a fork and a real image save."
  (let* ((directory (merge-pathnames (format nil "~A/" identifier)
                                     (sbcl-generations::generation-store-root store)))
         (core      (merge-pathnames "image.core" directory))
         (manifest  (merge-pathnames "manifest.sexp" directory)))
    (tests--write-core core bytes)
    (sbcl-generations::store--write-form
     manifest
     (append (list :generation
                   :version (sbcl-generations::generation-store-manifest-version
                             store)
                   :id   identifier
                   :core (namestring core))
             metadata
             (list :sbcl-version             (lisp-implementation-version)
                   :operating-system         (software-type)
                   :operating-system-version (software-version)
                   :architecture             (machine-type)
                   :created-at               created-at)))
    manifest))

(defun tests--manifests (root)
  "Exercise manifest loading, listing, and compatibility."
  (let ((store (tests--store root)))
    (tests--publish-fake store "alpha" :created-at 100
                                       :metadata   '(:source-commit "aaa"))
    (tests--publish-fake store "beta" :created-at 200)
    (let ((generations (generation-list store)))
      (test-assert (= (length generations) 2)
                   "every readable generation is listed")
      (test-assert (string= (generation-identifier (first generations)) "beta")
                   "generations are listed newest first")
      (test-assert (notany #'generation-foreign-sbcl-version-p generations)
                   "generations saved by this SBCL version are not foreign")
      (test-assert (every #'generation-compatible-p generations)
                   "a generation saved by this runtime is compatible"))
    (test-assert (string= (generation-identifier (generation-find store "alpha"))
                          "alpha")
                 "a generation is found by identifier")
    (test-assert (null (generation-find store "missing"))
                 "an unknown identifier is not found")
    (test-assert (equal (getf (generation-metadata (generation-find store "alpha"))
                              :source-commit)
                        "aaa")
                 "host metadata survives the manifest round trip")
    (let* ((directory (merge-pathnames "gamma/"
                                       (sbcl-generations::generation-store-root store)))
           (manifest  (merge-pathnames "manifest.sexp" directory))
           (record    (list :generation :version 1 :id "gamma"
                            :core       (namestring (merge-pathnames "image.core" directory))
                            :created-at 300)))
      (sbcl-generations::store--write-form
       manifest (append record '(:sbcl-version "0.0.0-not-this-runtime")))
      (let ((gamma (generation-find store "gamma")))
        (test-assert (not (null gamma))
                     "a generation with a foreign runtime still loads")
        (multiple-value-bind (compatible reason code) (generation-compatible-p gamma)
          (declare (ignore reason))
          (test-assert (and (null compatible) (eq code :core-missing))
                       "the foreign generation has no core"))
        (test-assert (eq (checkpoint-stage (lambda () (generation-select store gamma)))
                         :selection)
                     "an incompatible generation cannot be selected")
        (delete-file manifest)
        (test-assert (generation-foreign-sbcl-version-p gamma)
                     "loaded metadata identifies a foreign SBCL version without either file"))
      (dolist (version-property '(nil (:sbcl-version "") (:sbcl-version 42)))
        (sbcl-generations::store--write-form manifest (append record version-property))
        (test-assert (null (generation-foreign-sbcl-version-p
                            (generation-load-manifest manifest store)))
                     "a missing, empty, or non-string version is not a foreign SBCL version")))
    (test-assert (eq (checkpoint-stage
                      (lambda ()
                        (generation-load-manifest
                         (tests--write-core (merge-pathnames "bad.sexp" root) 16)
                         store)))
                     :manifest)
                 "a manifest that is not a generation record is refused")
    (let ((escaping (merge-pathnames "escaping/manifest.sexp"
                                     (sbcl-generations::generation-store-root store))))
      (sbcl-generations::store--write-form escaping
                                 (list :generation :version 1 :id "escaping"
                                       :core "/etc/passwd" :created-at 400))
      (test-assert (eq (checkpoint-stage
                        (lambda () (generation-load-manifest escaping store)))
                       :manifest)
                   "a core outside its artifact directory is refused")))
  nil)

(defun tests--compatibility-reasons (root)
  "Exercise structured compatibility diagnostics without a second policy check."
  (let* ((store    (tests--store root))
         (manifest (tests--publish-fake store "healthy"))
         (healthy  (generation-load-manifest manifest store)))
    (multiple-value-bind (compatible reason code)
        (generation-compatible-p healthy store)
      (test-assert (and (eq compatible t) (null reason) (null code))
                   "compatible generations have no failure reason"))
    (loop for (key current) on (sbcl-generations::generation--runtime-properties)
            by #'sbcl-generations::generations--plist-next
          for index from 0
          do (let* ((identifier (format nil "foreign-~D" index))
                    (pathname   (tests--publish-fake
                                 store identifier
                                 :metadata (list key "foreign-runtime")))
                    (generation (generation-load-manifest pathname store)))
               (multiple-value-bind (compatible reason code)
                   (generation-compatible-p generation store)
                 (test-assert (and (null compatible) (eq code key)
                                   (search "foreign-runtime" reason)
                                   (search current reason))
                              "runtime failures identify saved and current properties"))))
    (delete-file (generation-core-pathname healthy))
    (multiple-value-bind (compatible reason code)
        (generation-compatible-p healthy store)
      (test-assert (and (null compatible) (eq code :core-missing) (stringp reason))
                   "a missing core has a structured diagnostic"))
    (tests--write-core (generation-core-pathname healthy) 16)
    (multiple-value-bind (compatible reason code)
        (generation-compatible-p healthy store)
      (test-assert (and (null compatible) (eq code :core-size) (stringp reason))
                   "a truncated core has a structured diagnostic"))
    (tests--write-core (generation-core-pathname healthy) (* 2 1024 1024))
    (with-open-file (stream manifest :direction :output :if-exists :supersede)
      (write-string "(" stream))
    (multiple-value-bind (compatible reason code)
        (generation-compatible-p healthy store)
      (test-assert (and (null compatible) (eq code :manifest-unreadable)
                        (stringp reason))
                   "a malformed manifest is reported without signaling"))
    (delete-file manifest)
    (multiple-value-bind (compatible reason code)
        (generation-compatible-p healthy store)
      (test-assert (and (null compatible) (eq code :manifest-unreadable)
                        (stringp reason))
                   "a missing manifest is reported without signaling")))
  nil)

(defun tests--selection (root)
  "Exercise the selection pointer and the rollback request."
  (let ((store (tests--store root)))
    (tests--publish-fake store "alpha" :created-at 100)
    (tests--publish-fake store "beta" :created-at 200)
    (test-assert (null (generation-selected store))
                 "no generation is selected before one is chosen")
    (generation-select store (generation-find store "alpha"))
    (test-assert (string= (generation-identifier (generation-selected store))
                          "alpha")
                 "the selected generation is reported back")
    (generation-select store (generation-find store "beta"))
    (test-assert (string= (generation-identifier (generation-selected store))
                          "beta")
                 "selecting again replaces the previous selection")
    (test-assert
     (handler-case
         (progn (generation-request-rollback store "alpha") nil)
       (rollback-requested (condition)
         (string= (sbcl-generations:rollback-requested-generation-identifier
                   condition)
                  "alpha")))
     "a rollback request signals and names its generation")
    (test-assert (string= (generation-identifier (generation-selected store))
                          "alpha")
                 "a rollback request selects durably before it signals")
    (test-assert (eq (checkpoint-stage
                      (lambda () (generation-request-rollback store "missing")))
                     :selection)
                 "rolling back to an unknown generation is refused")
    (let ((sbcl-generations:*checkpoint-in-progress-p* t))
      (test-assert (eq (checkpoint-stage
                        (lambda ()
                          (generation-select store (generation-find store "beta"))))
                       :selection)
                   "selection is refused while a checkpoint publishes")))
  nil)

(defun tests--backend-validation (root)
  "Exercise backend construction and publication refusals."
  (let ((store (tests--store root)))
    (test-assert (eq (checkpoint-stage
                      (lambda ()
                        (make-checkpoint-backend :toplevel-function
                                                 (lambda (arguments)
                                                   (declare (ignore arguments))
                                                   nil))))
                     :backend)
                 "a backend without a store is refused")
    (test-assert (eq (checkpoint-stage
                      (lambda () (make-checkpoint-backend :store store)))
                     :backend)
                 "a backend without a toplevel function is refused")
    (test-assert (eq (checkpoint-stage
                      (lambda ()
                        (make-generation-store :root (merge-pathnames "x/" root))))
                     :selection)
                 "a store without a pointer pathname is refused")
    (let ((generation (generation-find store "absent")))
      (test-assert (null generation)
                   "an empty store lists nothing"))
    (tests--publish-fake store "delta" :created-at 500)
    (let ((delta (generation-find store "delta")))
      (test-assert (eq (checkpoint-stage
                        (lambda () (generation-publish store delta)))
                       :publish)
                   "publishing without a saved core is refused")))
  nil)

(defun tests--single-thread-preflight ()
  "Exercise the public live-thread checkpoint preflight."
  (test-assert (eq (checkpoint-single-threaded-p) t)
               "the current thread alone is reported exactly true")
  (let ((started (sb-thread:make-semaphore :count 0))
        (release (sb-thread:make-semaphore :count 0))
        (thread  nil))
    (unwind-protect
         (progn
           (setf thread
                 (sb-thread:make-thread
                  (lambda ()
                    (sb-thread:signal-semaphore started)
                    (sb-thread:wait-on-semaphore release))
                  :name "sbcl-generations predicate test"))
           (sb-thread:wait-on-semaphore started)
           (test-assert (eq (checkpoint-single-threaded-p) nil)
                        "another live Lisp thread is reported exactly false"))
      (when thread
        (sb-thread:signal-semaphore release)
        (sb-thread:join-thread thread))))
  nil)

(defun tests--checkpoint-precheck-order (root)
  "Test precheck completion and failure before either backend's host context."
  (loop for constructor in (list #-win32 #'make-checkpoint-backend
                                #'sbcl-generations:make-restart-checkpoint-backend)
        for index from 0
        do (dolist (fail-p '(nil t))
             (let* ((precheck-count   0)
                    (around-entered-p nil)
                    (backend
                      (funcall constructor
                               :store             (tests--store
                                                   (merge-pathnames (format nil "~D-~A/" index fail-p) root)
                                                   :manifest-version 7)
                               :toplevel-function (lambda (arguments)
                                                    (declare (ignore arguments)))
                               :precheck-function
                               (lambda ()
                                 (incf precheck-count)
                                 (when fail-p
                                   (error 'checkpoint-error :message "Precheck failed."
                                                            :stage   :validation))
                                 :prechecked)
                               :around-function
                               (lambda (thunk)
                                 (declare (ignore thunk))
                                 (setf around-entered-p t)
                                 (error 'checkpoint-error :message "Stop before saving."
                                                          :stage   :validation)))))
               (handler-case (checkpoint-create backend)
                 (checkpoint-error () nil))
               (test-assert (= precheck-count 1) "each request runs its precheck once")
               (test-assert (eq around-entered-p (not fail-p))
                            "only a completed precheck enters the host context"))))
  nil)

(defun tests--checkpoint (root)
  "Exercise one real non-stopping checkpoint end to end.

This forks, saves a genuine image, boots it to confirm its identity, and
publishes it independently of the supervised restart mechanism."
  (let* ((store           (tests--store root :manifest-version 7))
         (prepared        nil)
         (resumed         nil)
         (around-active-p nil)
         (backend
           (make-checkpoint-backend
            :store               store
            :toplevel-function   (lambda (arguments)
                                   (declare (ignore arguments))
                                   nil)
            :identifier-function (lambda () "checkpointed")
            :precheck-function   (lambda () :prechecked)
            :around-function     (lambda (thunk)
                                   (setf around-active-p t)
                                   (unwind-protect (funcall thunk)
                                     (setf around-active-p nil)))
            :metadata-function   (lambda (identifier precheck)
                                   (list :requested-by identifier
                                         :precheck     precheck))
            :validate-function   (lambda (precheck)
                                   (and (eq precheck :prechecked) :validated))
            :prepare-function    (lambda (generation)
                                   (declare (ignore generation))
                                   (unless around-active-p
                                     (error 'checkpoint-error :message "Saver left the host context."
                                                              :stage   :save))
                                   (setf prepared t))
            :resume-function     (lambda (state)
                                   (setf resumed state))
            :probe-runner
            (sbcl-generations:make-sbcl-core-probe-runner
             :command (or (uiop:getenv "SBCL_GENERATIONS_SBCL")
                          (namestring sb-ext:*runtime-pathname*))))))
    (test-assert (checkpoint-single-threaded-p)
                 "the test image is single threaded before checkpointing")
    (let ((generation (checkpoint-create backend)))
      (test-assert (not around-active-p) "the parent leaves the host context after fork")
      (test-assert (eq (generation-status generation) :pending)
                   "a fresh checkpoint is pending while its coordinator runs")
      (test-assert (eq resumed :validated)
                   "the resume hook receives the validate hook's state")
      (test-assert (not prepared)
                   "the parent does not run the saver's prepare hook")
      (loop repeat 1200
            until (not (eq (generation-status generation) :pending))
            do (sleep 0.25))
      (test-assert (eq (generation-status generation) :ready)
                   (format nil "the checkpoint published, status ~S"
                           (generation-status generation)))
      (test-assert (probe-file (generation-core-pathname generation))
                   "the published core exists")
      (test-assert (not (probe-file
                         (sbcl-generations:generation-temporary-core-pathname
                          generation)))
                   "the unpublished core was renamed rather than copied")
      (test-assert (generation-compatible-p generation)
                   "the published core is compatible with this runtime")
      (let ((loaded (generation-find store "checkpointed")))
        (test-assert (not (null loaded))
                     "the published generation is listed")
        (test-assert (equal (getf (generation-metadata loaded) :requested-by)
                            "checkpointed")
                     "the metadata hook reached the manifest")
        (test-assert (eql (getf (generation-metadata loaded) :version) 7)
                     "the host manifest version was written")
        (test-assert (eq (getf (generation-metadata loaded) :precheck) :prechecked)
                     "the precheck value reaches the metadata hook"))
      (test-assert (string= (generation-identifier (generation-selected store))
                            "checkpointed")
                   "publication selects the generation it published")
      (test-assert (not sbcl-generations:*checkpoint-in-progress-p*)
                   "the watcher clears the in-progress flag")))
  nil)

(defclass tests--matching-runner (sbcl-generations:generation-core-probe-runner)
  ()
  (:documentation "Return the expected probe response for a placeholder core."))

(defmethod sbcl-generations:generation-core-probe-run
    ((runner tests--matching-runner) generation)
  (generation-core-probe-output (sbcl-generations:generation-core-probe-record generation)))

(defun tests--publication-collision (root)
  "Protect the selected artifact against duplicate publication and failed writes."
  (let* ((store    (tests--store root))
         (manifest (tests--publish-fake store "first"))
         (original (generation-load-manifest manifest store))
         (record   (uiop:read-file-string manifest))
         (runner   (make-instance 'tests--matching-runner)))
    (generation-select store original)
    (flet ((publish (target id)
             (let ((pending (sbcl-generations:generation-recreate-pending
                             target :identifier id :created-at 200)))
               (tests--write-core (sbcl-generations:generation-temporary-core-pathname pending) 64)
               (generation-publish target pending :probe-runner runner))))
      (test-assert (eq :publish (checkpoint-stage (lambda () (publish store "first"))))
                   "a complete generation cannot be published over")
      (let ((failing (tests--store root :write-function
                                   (lambda (path form)
                                     (declare (ignore path form))
                                     (throw 'write-failed :failed)))))
        (test-assert (eq :failed (catch 'write-failed (publish failing "second")))
                     "the fresh publication reached the manifest writer")))
    (test-assert (and (string= record (uiop:read-file-string manifest))
                      (string= "first" (generation-identifier (generation-selected store)))
                      (generation-compatible-p original store))
                 "the original manifest, selection and full-sized core survived")))

#-win32
(defun tests--watcher-failure (root)
  "Exercise the synchronous fallback with a real coordinator exit."
  (let* ((store (tests--store root))
         (generation (generation-load-manifest (tests--publish-fake store "saved") store))
         (sbcl-generations:*checkpoint-in-progress-p* t)
         (warned nil))
    (assert (checkpoint-single-threaded-p))
    (let ((pid (sb-posix:fork)))
      (when (zerop pid)
        (sb-posix:_exit 0))
      (setf (generation-status generation) :pending)
      (handler-bind ((warning (lambda (warning)
                                (setf warned t)
                                (muffle-warning warning))))
        (sbcl-generations::checkpoint--start-watcher
         generation pid (lambda (function &key name)
                          (declare (ignore function name))
                          (error "Watcher unavailable"))))
      (test-assert (and warned (eq :ready (generation-status generation))
                        (not sbcl-generations:*checkpoint-in-progress-p*))
                   "watcher failure waits for success and clears the busy flag")
      (test-assert (eq generation (generation-select store generation))
                   "selection works after synchronous reaping"))))

(defun tests--direct-lookup (root)
  "Count reads for a canonical hit and exercise a legacy directory."
  (let* ((reads 0)
         (store (tests--store root :read-function
                              (lambda (path)
                                (incf reads)
                                (sbcl-generations::store--read-form path)))))
    (dotimes (index 50)
      (tests--publish-fake store (format nil "id~D" index) :bytes 16))
    (test-assert (and (generation-find store "id49") (= 1 reads))
                 "a canonical hit requires one manifest read")
    (let* ((manifest (tests--publish-fake store "legacy" :bytes 16))
           (record (sbcl-generations::store--read-form manifest)))
      (setf (getf (rest record) :id) "elsewhere")
      (sbcl-generations::store--write-form manifest record)
      (test-assert (and (null (generation-find store "legacy"))
                        (generation-find store "elsewhere"))
                   "lookup checks identity and supports noncanonical layouts")
      (sbcl-generations::store--write-form manifest :invalid)
      (test-assert (null (generation-find store "legacy"))
                   "an invalid direct manifest is skipped"))))

(defun tests--stale-selection (root)
  "Reject a changed manifest without replacing an earlier selection."
  (let* ((store    (tests--store root))
         (manifest (tests--publish-fake store "candidate"))
         (cached   (generation-load-manifest manifest store)))
    (generation-select store (generation-load-manifest (tests--publish-fake store "prior") store))
    (dolist (key '(:id :core))
      (let ((record (copy-list (generation-metadata cached))))
        (setf (getf record key)
              (ecase key
                (:id "different")
                (:core (namestring (merge-pathnames "other.core" manifest)))))
        (sbcl-generations::store--write-form manifest (cons :generation record))
        (test-assert (eq :selection (checkpoint-stage (lambda () (generation-select store cached))))
                     "the cached and retained identities must match")
        (test-assert (string= "prior" (generation-identifier (generation-selected store)))
                     "the previous generation is still selected")))))

(defun run-tests ()
  "Run every sbcl-generations regression test."
  (setf *test-count* 0)
  (let ((root (tests--temporary-root)))
    (unwind-protect
         (progn
           (tests--manifests (merge-pathnames "manifests/" root))
           (tests--compatibility-reasons (merge-pathnames "compatibility/" root))
           (tests--selection (merge-pathnames "selection/" root))
           (tests--stale-selection (merge-pathnames "stale/" root))
           (tests--direct-lookup (merge-pathnames "lookup/" root))
           (tests--publication-collision (merge-pathnames "collision/" root))
           #-win32
           (tests--watcher-failure (merge-pathnames "watcher/" root))
           (tests--backend-validation (merge-pathnames "validation/" root))
           (tests--single-thread-preflight)
           (tests--restart-checkpoint (merge-pathnames "restart/" root))
           (tests--image-records (merge-pathnames "image-records/" root))
           (tests--source-provenance (merge-pathnames "source-provenance/" root))
           #-win32
           (tests--image-install (merge-pathnames "image-install/" root))
           (tests--checkpoint-precheck-order (merge-pathnames "precheck-order/" root))
           #-win32
           (tests--checkpoint (merge-pathnames "checkpoint/" root)))
      (tests--delete-root root)))
  (format t "~&~:D sbcl-generations tests passed.~%" *test-count*)
  nil)
