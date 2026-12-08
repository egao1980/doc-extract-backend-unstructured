(in-package #:doc-extract-backend-unstructured)

;;; Unstructured element JSON through json-protocol (default backend jzon).

(defun %json->elements (value)
  "json-protocol value → the element shape: arrays as lists, null as NIL."
  (cond
    ((eq value :null) nil)
    ((stringp value) value)
    ((vectorp value) (map 'list #'%json->elements value))
    ((hash-table-p value)
     (maphash (lambda (k v)
                (setf (gethash k value) (%json->elements v)))
              value)
     value)
    (t value)))

(defun %decode-json (thunk)
  (handler-case (%json->elements (funcall thunk))
    (json-protocol:json-error (e)
      (error 'doc-extract-error
             :message (format nil "invalid unstructured JSON: ~a" e)
             :cause e))))

(defun decode-unstructured-json (source)
  "SOURCE is a JSON string, UTF-8 octet vector, already-parsed list, or
hash-table. Objects decode to EQUAL hash-tables, arrays to lists, null and
false to NIL. Malformed JSON signals DOC-EXTRACT-ERROR (cause: the
json-protocol condition)."
  (cond
    ((stringp source)
     (%decode-json (lambda () (json-protocol:decode source))))
    ((or (listp source) (hash-table-p source))
     source)
    ((and (vectorp source) (not (stringp source)))
     (if (and (plusp (length source))
              (typep (aref source 0) '(unsigned-byte 8)))
         (%decode-json
          (lambda ()
            (json-protocol:decode-octets
             (coerce source '(vector (unsigned-byte 8))))))
         source))
    (t
     (error 'doc-extract-error
            :message (format nil "cannot decode unstructured JSON from ~s"
                             (type-of source))))))
