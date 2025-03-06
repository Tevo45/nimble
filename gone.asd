;;;;

(defsystem "gone"
  :depends-on ("gone/server")
  :class :package-inferred-system
  :entry-point "gone/server:main"
  :build-operation program-op)
