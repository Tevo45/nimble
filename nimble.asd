;;;;

(defsystem "nimble"
  :depends-on ("nimble/server")
  :class :package-inferred-system
  :entry-point "nimble/server:main"
  :build-pathname #.(make-pathname :directory '(:relative "build") :name "nimble")
  :build-operation program-op)
