(error "Can't build contribs with ASDF")

(defsystem "sb-sprof"
  :description "A statistical profiler."
  :serial t
  :components ((:file "package")
               (:file "record")
               (:file "markers")
               (:file "call-counting")
               (:file "graph")
               (:file "firefox")
               (:file "report")
               (:file "interface")
               (:file "disassemble")))
