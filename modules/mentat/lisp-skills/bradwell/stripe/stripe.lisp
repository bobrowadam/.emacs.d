(defpackage #:stripe
  (:use #:cl)
  (:import-from #:mentat-kernel #:auth-secret)
  (:import-from #:mentat-http #:jget #:obj #:request #:http-error #:http-error-status)
  (:export #:diagnose-event #:inspect-customer #:customer-history)
  (:documentation
   "Diagnose Bradwell Stripe payments and account state without writes.

  (stripe:diagnose-event \"evt_...\")
  (stripe:inspect-customer \"cus_...\")
  (stripe:customer-history \"cus_...\" :invoices :limit 10)

History kinds: :PAYMENT-METHODS, :INVOICES, :PAYMENT-INTENTS, :CHARGES,
:SETUP-INTENTS. Confirm the exact customer or event ID and share only fields
necessary for the diagnosis. Never expose keys or unnecessary customer data.
This skill has no write endpoints. Check https://docs.stripe.com/api before
live use; any mutation is a separate operation requiring explicit approval."))

(in-package #:stripe)

(defun check-id (id prefix)
  (unless (and (stringp id) (cl-ppcre:scan (format nil "\\A~A[A-Za-z0-9_]+\\z" prefix) id))
    (error "Expected a Stripe ID beginning ~A" prefix))
  id)

(defun get-json (path &optional query)
  (multiple-value-bind (body status)
      (handler-case
          (request :get (concatenate 'string "https://api.stripe.com/v1/" path)
                   :query query :max-redirects 0 :timeout 30
                   :authorization (auth-secret :host "api.stripe.com" :user "apikey"))
        (http-error (e) (error "Stripe request failed (HTTP ~D)." (http-error-status e))))
    (unless (<= 200 status 299) (error "Stripe request failed (HTTP ~D)." status))
    (unless (hash-table-p body) (error "Stripe response was not a JSON object."))
    body))

(defun fields (object &rest names)
  (apply #'obj (loop for name in names append (list name (jget object name)))))

(defun id-of (object)
  (if (stringp object) object (jget object "id")))

(defun invoice-intent (invoice)
  (let ((direct (jget invoice "payment_intent")))
    (if (id-of direct) direct (jget invoice "payments" "data" 0 "payment" "payment_intent"))))

(defun error-summary (value)
  (when (hash-table-p value) (fields value "type" "code" "decline_code" "message" "doc_url")))

(defun charge-summary (charge)
  (when (id-of charge)
    (if (stringp charge) (obj "id" charge)
        (let ((summary (fields charge "id" "created" "amount" "currency" "paid"
                              "status" "failure_code" "failure_message")))
          (setf (gethash "payment_method_type" summary) (jget charge "payment_method_details" "type")
                (gethash "outcome" summary) (fields (jget charge "outcome")
                                                    "type" "reason" "network_status" "seller_message"))
          summary))))

(defun intent-summary (intent)
  (if (stringp intent) (obj "id" intent)
      (let* ((summary (fields intent "id" "created" "status" "amount" "amount_received" "currency"))
             (charge (jget intent "latest_charge"))
             (details (jget charge "payment_method_details"))
             (type (jget details "type"))
             (instrument (and (stringp type) (jget details type))))
        (setf (gethash "payment_method_id" summary) (id-of (jget intent "payment_method"))
              (gethash "payment_method_type" summary) type
              (gethash "brand" summary) (jget instrument "brand")
              (gethash "last4" summary) (jget instrument "last4")
              (gethash "latest_charge" summary) (charge-summary charge)
              (gethash "last_payment_error" summary) (error-summary (jget intent "last_payment_error")))
        summary)))

(defun invoice-summary (invoice)
  (let ((summary (fields invoice "id" "created" "status" "amount_due" "amount_paid"
                         "amount_remaining" "currency" "attempt_count" "collection_method"
                         "billing_reason" "next_payment_attempt")))
    (setf (gethash "payment_intent_id" summary) (id-of (invoice-intent invoice))
          (gethash "customer_id" summary) (id-of (jget invoice "customer"))
          (gethash "has_default_payment_method" summary) (not (null (id-of (jget invoice "default_payment_method"))))
          (gethash "has_default_source" summary) (not (null (id-of (jget invoice "default_source")))))
    summary))

(defun diagnose-event (event-id)
  "Return bounded invoice, intent and charge diagnostics for EVENT-ID."
  (let* ((event (get-json (format nil "events/~A" (check-id event-id "evt_"))))
         (object (jget event "data" "object"))
         (invoice (and (equal (jget object "object") "invoice") object))
         (reference (invoice-intent invoice))
         (intent (if (stringp reference)
                     (get-json (format nil "payment_intents/~A" (check-id reference "pi_"))
                               '(("expand[]" . "latest_charge")))
                     reference)))
    (obj "event" (fields event "id" "type" "created" "livemode")
         "invoice" (and invoice (invoice-summary invoice))
         "payment_intent" (and (id-of intent) (intent-summary intent)))))

(defun inspect-customer (customer-id)
  "Return non-contact account and payment-default state for CUSTOMER-ID."
  (let* ((customer (get-json (format nil "customers/~A" (check-id customer-id "cus_"))))
         (summary (fields customer "id" "created" "deleted" "delinquent")))
    (setf (gethash "has_default_payment_method" summary)
          (not (null (id-of (jget customer "invoice_settings" "default_payment_method"))))
          (gethash "has_default_source" summary)
          (not (null (id-of (jget customer "default_source")))))
    summary))

(defun method-summary (method)
  (let* ((type (jget method "type"))
         (details (and (stringp type) (jget method type)))
         (summary (fields method "id" "type" "created")))
    (dolist (key '("brand" "last4" "exp_month" "exp_year") summary)
      (setf (gethash key summary) (jget details key)))))

(defun setup-intent-summary (intent)
  (let ((summary (fields intent "id" "created" "status" "usage")))
    (setf (gethash "payment_method_id" summary) (id-of (jget intent "payment_method"))
          (gethash "last_setup_error" summary) (error-summary (jget intent "last_setup_error")))
    summary))

(defun customer-history (customer-id kind &key (limit 100))
  "Return up to LIMIT sanitized history items (newest first) of KIND for CUSTOMER-ID."
  (check-id customer-id "cus_")
  (check-type limit (integer 1 100))
  (multiple-value-bind (path transform)
      (ecase kind
        (:payment-methods (values (format nil "customers/~A/payment_methods" customer-id) #'method-summary))
        (:invoices (values "invoices" #'invoice-summary))
        (:payment-intents (values "payment_intents" #'intent-summary))
        (:charges (values "charges" #'charge-summary))
        (:setup-intents (values "setup_intents" #'setup-intent-summary)))
    (let* ((query (append (list (cons "limit" limit))
                          (unless (eq kind :payment-methods) (list (cons "customer" customer-id)))
                          (when (eq kind :payment-intents) '(("expand[]" . "data.latest_charge")))))
           (response (get-json path query))
           (items (jget response "data")))
      (unless (and (vectorp items) (not (stringp items))) (error "Stripe returned no history array."))
      (obj "has_more" (jget response "has_more") "items" (map 'vector transform items)))))
