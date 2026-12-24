(defsystem "doc-extract-backend-unstructured"
  :version "0.1.2"
  :description "Unstructured-API HTTP backend for doc-extract-protocol (http-protocol multipart; injectable http-fn)"
  :author "Nikolai Matiushev"
  :license "MIT"
  :depends-on ("doc-extract-protocol" (:version "http-protocol" "0.4.1") "encoding-protocol"
               (:version "json-protocol" "0.3.0") "json-backend-jzon"
               (:version "html-protocol" "0.1.3") "html-backend-plump")
  ;; mime-protocol is a dependency of http-protocol 0.4.1; the CI client image
  ;; still walks its loaded 0.4.0 and misses it (egao1980/cl-repository#129).
  :properties (:cl-repo (:ci (:with ("mime-protocol"))))
  :serial t
  :pathname "src"
  :components ((:file "package")
               (:file "conditions")
               (:file "decode")
               (:file "elements")
               (:file "backend"))
  :in-order-to ((test-op (test-op "doc-extract-backend-unstructured/tests"))))

(defsystem "doc-extract-backend-unstructured/tests"
  :depends-on ("doc-extract-backend-unstructured" (:version "rove" "0.15.1") (:version "rove-fixtures" "0.1.2"))
  :pathname "tests"
  :serial t
  :components ((:file "package")
               (:file "backend-test")
               (:file "http-fn-test"))
  :perform (test-op (o c)
             (unless (symbol-call :rove :run c)
               (error "tests failed for ~A" (component-name c)))))
