(in-package #:sbcl-generations)

;;;; -- Default Portable Storage --

(defun store--print-form (form stream)
  "Write FORM to STREAM so that any reader reproduces it exactly."
  (let ((*print-base*     10)
        (*print-case*     :upcase)
        (*print-circle*   nil)
        (*print-length*   nil)
        (*print-level*    nil)
        (*print-pretty*   nil)
        (*print-radix*    nil)
        (*print-readably* t))
    (write form :stream stream)
    (terpri stream)))

(defun store--write-form (pathname form)
  "Publish FORM at PATHNAME by writing a neighbour file and renaming it.

This default uses nothing outside Common Lisp and UIOP, so a minimal image can
publish a generation without loading a filesystem or foreign-function library.
It therefore cannot set a file mode; pass a host writer to the store when the
permissions matter."
  (ensure-directories-exist pathname)
  (let ((temporary (make-pathname
                    :name     (concatenate 'string
                                           "."
                                           (or (pathname-name pathname) "record")
                                           "-tmp")
                    :type     (pathname-type pathname)
                    :defaults pathname)))
    (with-open-file (stream temporary
                            :direction         :output
                            :if-exists         :supersede
                            :if-does-not-exist :create
                            :external-format   :utf-8)
      (store--print-form form stream)
      (finish-output stream))
    (uiop:rename-file-overwriting-target temporary pathname)
    pathname))

(defun store--read-form (pathname)
  "Return the single portable form stored at PATHNAME.

Evaluation is disabled while reading, because a generation record is data
written by another process and may have been tampered with."
  (with-open-file (stream pathname :direction :input :external-format :utf-8)
    (let* ((*read-eval* nil)
           (end         (list :end))
           (form        (read stream nil end)))
      (when (eq form end)
        (generations--fail :manifest
                           "A generation record holds no form."
                           :pathname pathname))
      (unless (eq (read stream nil end) end)
        (generations--fail :manifest
                           "A generation record holds more than one form."
                           :pathname pathname))
      form)))


;;;; -- Generation Store --

(defclass generation-store ()
  ((root
    :initarg       :root
    :reader        generation-store-root
    :type          pathname
    :documentation "The directory holding one subdirectory per generation.")
   (current-pathname
    :initarg       :current-pathname
    :reader        generation-store-current-pathname
    :type          pathname
    :documentation "The pointer file naming the generation selected for restart.")
   (core-name
    :initarg       :core-name
    :reader        generation-store-core-name
    :type          string
    :documentation "The published core file name inside a generation directory.")
   (temporary-core-name
    :initarg       :temporary-core-name
    :reader        generation-store-temporary-core-name
    :type          string
    :documentation "The unpublished core file name the saver child writes.")
   (manifest-version
    :initarg       :manifest-version
    :reader        generation-store-manifest-version
    :type          (integer 1)
    :documentation "The manifest version this store writes, owned by the host.")
   (accepted-manifest-versions
    :initarg       :accepted-manifest-versions
    :reader        generation-store-accepted-manifest-versions
    :type          list
    :documentation "Every manifest version this store still loads.")
   (manifest-validator
    :initarg       :manifest-validator
    :reader        generation-store-manifest-validator
    :type          (or null function)
    :documentation "A host check of one loaded manifest plist, or NIL for none.")
   (publish-validator
    :initarg       :publish-validator
    :reader        generation-store-publish-validator
    :type          (or null function)
    :documentation "A host check of one generation's artifacts before publication.")
   (write-function
    :initarg       :write-function
    :reader        generation-store-write-function
    :type          function
    :documentation "Publishes one portable form atomically at a pathname.")
   (read-function
    :initarg       :read-function
    :reader        generation-store-read-function
    :type          function
    :documentation "Returns the single portable form stored at a pathname."))
  (:documentation "Where retained generations live and how their manifests read."))

(defun make-generation-store
    (&key
       root
       current-pathname
       (core-name "generation.core")
       (temporary-core-name ".generation.core.tmp")
       (manifest-version 1)
       (accepted-manifest-versions nil)
       manifest-validator
       publish-validator
       (write-function #'store--write-form)
       (read-function #'store--read-form))
  "Create a validated generation store beneath ROOT.

CURRENT-PATHNAME names the pointer file recording which generation should be
booted next; keep it outside ROOT when the host wants selection to survive
clearing the generations themselves.

MANIFEST-VERSION is written into every new manifest and belongs to the host,
because the host owns the metadata the manifest carries.
ACCEPTED-MANIFEST-VERSIONS lists every version still readable and defaults to
MANIFEST-VERSION alone. MANIFEST-VALIDATOR receives one loaded manifest plist
and signals when the host's own fields are missing or malformed; the library
checks only its own fields. PUBLISH-VALIDATOR receives one generation just
before its core is renamed into place and signals when a host artifact the
generation depends on is missing.

WRITE-FUNCTION and READ-FUNCTION carry portable forms to and from disk. The
defaults use nothing but Common Lisp, so a minimal recovery image can read a
store without loading a foreign-function or filesystem library. A host that
already has its own atomic state layer should pass it here instead, so both
processes agree on file modes and on how a truncated write is treated."
  (unless (and root current-pathname)
    (generations--fail :selection
                       "A generation store needs a root and a pointer pathname."))
  (unless (typep manifest-version '(integer 1))
    (generations--fail :selection
                       "A generation manifest version must be a positive integer."))
  (make-instance 'generation-store
                 :root                (uiop:ensure-directory-pathname root)
                 :current-pathname    (pathname current-pathname)
                 :core-name           core-name
                 :temporary-core-name temporary-core-name
                 :manifest-version    manifest-version
                 :accepted-manifest-versions
                 (or accepted-manifest-versions (list manifest-version))
                 :manifest-validator  manifest-validator
                 :publish-validator   publish-validator
                 :write-function      write-function
                 :read-function       read-function))


;;;; -- Generations --

(defclass generation ()
  ((identifier
    :initarg       :identifier
    :reader        generation-identifier
    :type          string
    :documentation "The stable generation identifier, also its directory name.")
   (directory
    :initarg       :directory
    :reader        generation-directory
    :type          pathname
    :documentation "The directory containing this generation's artifacts.")
   (core-pathname
    :initarg       :core-pathname
    :reader        generation-core-pathname
    :type          pathname
    :documentation "The atomically published core pathname.")
   (temporary-core-pathname
    :initarg       :temporary-core-pathname
    :reader        generation-temporary-core-pathname
    :type          pathname
    :documentation "The unpublished core pathname the saver child writes.")
   (manifest-pathname
    :initarg       :manifest-pathname
    :reader        generation-manifest-pathname
    :type          pathname
    :documentation "The portable manifest pathname.")
   (metadata
    :initarg       :metadata
    :initform      nil
    :reader        generation-metadata
    :type          list
    :documentation "Host properties spliced into the manifest and probe record.")
   (created-at
    :initarg       :created-at
    :reader        generation-created-at
    :type          (integer 0)
    :documentation "The creation time as a Common Lisp universal time.")
   (status
    :initarg       :status
    :initform      :pending
    :accessor      generation-status
    :type          (member :pending :ready :failed)
    :documentation "This process's view of the publication outcome.")
   (coordinator-pid
    :initform      nil
    :accessor      generation-coordinator-pid
    :type          (or null integer)
    :documentation "The coordinator process identifier while publication runs."))
  (:documentation "One saved image paired with the identity it was saved at."))

(defun generation--create-record (store identifier &key metadata)
  "Return a pending generation named IDENTIFIER within STORE."
  (let ((directory (merge-pathnames (format nil "~A/" identifier)
                                    (generation-store-root store))))
    (make-instance 'generation
                   :identifier        identifier
                   :directory         directory
                   :core-pathname
                   (merge-pathnames (generation-store-core-name store) directory)
                   :temporary-core-pathname
                   (merge-pathnames (generation-store-temporary-core-name store)
                                    directory)
                   :manifest-pathname (merge-pathnames "manifest.sexp" directory)
                   :metadata          (copy-list metadata)
                   :created-at        (get-universal-time)
                   :status            :pending)))

(defun generation--plain-identifier-p (identifier)
  "Return true for a portable single directory component."
  (and (stringp identifier) (plusp (length identifier))
       (not (member identifier '("." "..") :test #'string=))
       (every (lambda (character)
                (find character "abcdefghijklmnopqrstuvwxyzABCDEFGHIJKLMNOPQRSTUVWXYZ0123456789-_."))
              identifier)))

(defun generation-recreate-pending (store &key identifier created-at metadata)
  "Recreate an unpublished generation from a supervisor's durable request.

METADATA must be the exact GENERATION-METADATA recorded at the save boundary,
not the structural properties of a ready manifest. This does not select or
publish anything; call GENERATION-PUBLISH to probe and publish the saved core."
  (unless (and (typep store 'generation-store)
               (generation--plain-identifier-p identifier)
               (typep created-at '(integer 0))
               (listp metadata) (evenp (length metadata)))
    (generations--fail :manifest "Invalid pending checkpoint identity."))
  (let ((generation (generation--create-record store identifier :metadata metadata)))
    (setf (slot-value generation 'created-at) created-at)
    generation))

(defun generation--runtime-properties ()
  "Return the runtime identity a saved core must be booted by to be usable."
  (list :sbcl-version             (lisp-implementation-version)
        :operating-system         (software-type)
        :operating-system-version (software-version)
        :architecture             (machine-type)))

(defun generations--plist-next (tail)
  "Return plist TAIL without its first key and value."
  (nthcdr 2 tail))

(defun generation-manifest-form (generation store)
  "Return the portable ready manifest for GENERATION within STORE.

Host metadata is spliced in flat rather than nested, so a host replacing its own
reader with this library keeps reading the manifests it already wrote."
  (append (list :generation
                :version (generation-store-manifest-version store)
                :id   (generation-identifier generation)
                :core (namestring (generation-core-pathname generation)))
          (copy-list (generation-metadata generation))
          (generation--runtime-properties)
          (list :created-at (generation-created-at generation))))

(defun generation-core-probe-record (generation)
  "Return the exact identity GENERATION's saved core must report when booted."
  (append (list :sbcl-generations-core
                :version 1
                :generation-id (generation-identifier generation))
          (copy-list (generation-metadata generation))))

(defun generation-core-probe-output (record)
  "Return canonical one-line output for a saved-core probe RECORD.

Every printer variable is bound, so two processes agree on the text regardless
of the printer state either of them inherited."
  (with-output-to-string (stream)
    (let ((*print-base*     10)
          (*print-case*     :upcase)
          (*print-circle*   nil)
          (*print-length*   nil)
          (*print-level*    nil)
          (*print-pretty*   nil)
          (*print-radix*    nil)
          (*print-readably* t))
      (write record :stream stream)
      (terpri stream))))

(defun generation--write-form (store pathname form)
  "Atomically publish portable FORM at PATHNAME using STORE's writer."
  (funcall (generation-store-write-function store) pathname form)
  pathname)

(defun generation--read-form (store pathname)
  "Return the single portable form at PATHNAME using STORE's reader."
  (funcall (generation-store-read-function store) pathname))

(defun generation-record-failure (store generation &key stage detail)
  "Record a bounded checkpoint failure at STAGE beside GENERATION's artifacts.

The detail is truncated, because it may quote a condition report that a host
would rather not grow without bound in its state directory."
  (let ((pathname (merge-pathnames "failure.sexp"
                                   (generation-directory generation)))
        (text     (let ((printed (princ-to-string detail)))
                    (if (> (length printed) 4000)
                        (subseq printed 0 4000)
                        printed))))
    (generation--write-form store pathname
                            (list :checkpoint-failure
                                  :version 1
                                  :id     (generation-identifier generation)
                                  :time   (get-universal-time)
                                  :stage  stage
                                  :detail text))
    pathname))


;;;; -- Manifest Loading --

(defun generation--canonical-directory (directory)
  "Return DIRECTORY resolved through the filesystem when it exists, else as given.

A manifest records its core with the spelling the checkpoint saw, while a
directory listing reports the filesystem's own spelling. On Windows the two
differ whenever a temporary root uses an 8.3 short name such as RUNNER~1, so
containment is decided on resolved names wherever the filesystem can answer."
  (let ((directory (uiop:ensure-directory-pathname directory)))
    (handler-case (uiop:ensure-directory-pathname (truename directory))
      (file-error ()
        directory))))

(defun generation--directory-prefix-p (base directory)
  "Return true when directory pathname BASE is DIRECTORY or one of its ancestors.

Components compare case-insensitively, which is how Windows compares them."
  (let ((base-components      (pathname-directory base))
        (directory-components (pathname-directory directory)))
    (and (equalp (pathname-device base) (pathname-device directory))
         (<= (length base-components) (length directory-components))
         (every #'equalp base-components
                (subseq directory-components 0 (length base-components))))))

(defun generation--within-directory-p (pathname directory)
  "Return true when file PATHNAME lies in DIRECTORY, lexically or once resolved."
  (or (uiop:subpathp pathname directory)
      (and (uiop:absolute-pathname-p pathname)
           (not (wild-pathname-p pathname))
           (let ((file-directory (generation--canonical-directory
                                  (uiop:pathname-directory-pathname pathname)))
                 (base-directory (generation--canonical-directory directory)))
             (or (uiop:subpathp file-directory base-directory)
                 (and (uiop:os-windows-p)
                      (generation--directory-prefix-p base-directory file-directory)))))))

(defun generation--core-within-directory-p (core-pathname directory)
  "Return true when CORE-PATHNAME lies in DIRECTORY, lexically or once resolved."
  (generation--within-directory-p core-pathname directory))

(defun generation-load-manifest (pathname store)
  "Load and validate one ready generation manifest from PATHNAME within STORE."
  (let* ((pathname (pathname pathname))
         (form     (generation--read-form store pathname)))
    (unless (and (listp form)
                 (eq (first form) :generation)
                 (member (getf (rest form) :version)
                         (generation-store-accepted-manifest-versions store))
                 (stringp (getf (rest form) :id))
                 (plusp (length (getf (rest form) :id)))
                 (stringp (getf (rest form) :core)))
      (generations--fail :manifest
                         (format nil "Invalid generation manifest at ~A." pathname)
                         :pathname pathname))
    (let* ((properties    (rest form))
           (directory     (uiop:pathname-directory-pathname pathname))
           (core-pathname (pathname (getf properties :core))))
      (unless (generation--core-within-directory-p core-pathname directory)
        (generations--fail :manifest
                           "A generation core is outside its artifact directory."
                           :pathname pathname))
      (let ((validator (generation-store-manifest-validator store)))
        (when validator
          (funcall validator properties pathname)))
      (make-instance 'generation
                     :identifier        (getf properties :id)
                     :directory         directory
                     :core-pathname     core-pathname
                     :temporary-core-pathname
                     (merge-pathnames (generation-store-temporary-core-name store)
                                      directory)
                     :manifest-pathname pathname
                     :metadata          (copy-list properties)
                     :created-at        (or (getf properties :created-at) 0)
                     :status            :ready))))

(defun generation-foreign-sbcl-version-p (generation)
  "Return T if GENERATION records a nonempty SBCL version different from this one.
Read only the loaded metadata. Return NIL for a missing, empty, non-string,
or matching version. This predicate does not check the core or establish
compatibility."
  (let ((saved-version (getf (generation-metadata generation) :sbcl-version)))
    (and (stringp saved-version)
         (plusp (length saved-version))
         (not (string= saved-version (lisp-implementation-version))))))

(defun generation-compatible-p (generation &optional store)
  "Return whether GENERATION has a plausible core for this exact runtime.

The second value explains an incompatibility and the third identifies its
cause: a runtime-property keyword, :manifest-unreadable, :core-missing,
:core-unreadable or :core-size. Both are NIL for a compatible generation.
STORE supplies the reader; omit it only for the default store reader.
This static check does not replace boot-probing a core before publication."
  (block nil
    (let ((stage :manifest-unreadable))
      (handler-case
          (let* ((path (generation-manifest-pathname generation))
                 (properties
                   (if store
                       (generation-metadata (generation-load-manifest path store))
                       (rest (store--read-form path)))))
            (unless (and (equal (getf properties :id) (generation-identifier generation))
                         (equal (pathname (getf properties :core))
                                (generation-core-pathname generation)))
              (return (values nil "Manifest identity has changed." :manifest-unreadable)))
            (setf stage :core-unreadable)
            (unless (probe-file (generation-core-pathname generation))
              (return (values nil "Core file is missing." :core-missing)))
            (let ((size (with-open-file
                            (stream (generation-core-pathname generation)
                                    :direction    :input
                                    :element-type '(unsigned-byte 8))
                          (file-length stream))))
              (unless (> size 1048576)
                (return (values nil
                                (format nil "Core file is too small (~D bytes)." size)
                                :core-size))))
            (setf stage :manifest-unreadable)
            (loop for (key current) on (generation--runtime-properties)
                    by #'generations--plist-next
                  for saved = (getf properties key)
                  unless (equal saved current)
                    do (return-from generation-compatible-p
                         (values nil
                                 (format nil "~A mismatch: saved ~S, current ~S."
                                         key saved current)
                                 key)))
            (values t nil nil))
        (error (condition)
          (values nil
                  (format nil "~A: ~A." stage condition)
                  stage))))))
