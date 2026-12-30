;;; gptel-tools-test.el --- Tool schema regression tests -*- lexical-binding: t; -*-

(require 'ert)
(require 'gptel-request)

(defun gptel-tools-test--schema ()
  "Return a fresh schema with local references and root constraints."
  (copy-tree
   '(:type "object"
     :$defs (:Filter (:type "object" :properties (:label (:type "string"))
                     :additionalProperties t))
     :properties (:filters (:type "array" :items (:$ref "#/$defs/Filter")))
     :required ["filters"] :additionalProperties t :minProperties 1
     :allOf [(:properties (:filters (:minItems 1)))])
   t))

(defun gptel-tools-test--parameters (tool)
  "Serialize TOOL and return its parameters."
  (plist-get (plist-get (aref (gptel--parse-tools nil (list tool)) 0)
                        :function)
             :parameters))

(ert-deftest gptel-tools-full-input-schema ()
  (let* ((schema (gptel-tools-test--schema))
         (before (copy-tree schema t))
         (gptel--known-tools nil)
         (tool (gptel-make-tool
                :name "filter" :description "Filter items" :function #'identity
                :args '((:name "filters" :type array :items (:type string)))
                :input-schema schema))
         (parameters (gptel-tools-test--parameters tool)))
    (should (equal parameters before))
    (should (equal
             (json-parse-string (gptel--json-encode parameters)
                                :object-type 'plist :false-object :json-false)
             before))
    (should (equal (gptel--map-tool-args tool '(:filters ["x"])) '(["x"])))
    ;; Mutating the serialized request must not affect the stored schema.
    (aset (plist-get parameters :required) 0 "changed")
    (setf (plist-get (aref (plist-get parameters :allOf) 0) :properties) nil)
    (should (equal schema before))
    (should (equal (gptel-tools-test--parameters tool) before))))

(ert-deftest gptel-tools-full-input-schema-without-args ()
  (let* ((schema (gptel-tools-test--schema))
         (tool (gptel--make-tool :name "filter" :input-schema schema)))
    (should (equal (gptel-tools-test--parameters tool) schema))))

(ert-deftest gptel-tools-legacy-args ()
  (let* ((args (copy-tree
                '((:name "query" :type string :description "Query")
                  (:name "options" :type object :optional t
                   :properties (:tags (:type array :items (:type string))))) t))
         (tool (gptel--make-tool :name "search" :args args))
         (before (copy-tree args t))
         (parameters (gptel-tools-test--parameters tool)))
    (should
     (equal (gptel--json-encode parameters)
            (gptel--json-encode
             '(:type "object"
               :properties (:query (:type "string" :description "Query")
                            :options (:type "object"
                                      :properties (:tags (:type "array" :items (:type "string")))
                                      :required [] :additionalProperties :json-false))
               :required ["query"] :additionalProperties :json-false))))
    (setf (plist-get (plist-get (cadddr (plist-get parameters :properties))
                               :properties)
                     :tags)
          nil)
    (should (equal args before))
    (should (equal (gptel-tool-args tool)
                   (gptel--preprocess-tool-args (copy-tree before t))))))

(ert-deftest gptel-tools-legacy-no-args ()
  (should (equal (gptel-tools-test--parameters (gptel--make-tool :name "ping"))
                 '(:type "object" :properties nil))))

;;; gptel-tools-test.el ends here
