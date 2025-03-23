;;;;

(defsystem "nimble"
  :depends-on ("nimble/server")
  :class :package-inferred-system
  :entry-point "nimble/server:main"
  :build-operation program-op)
