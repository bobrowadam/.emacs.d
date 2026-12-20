;;;; linear.lisp --- Read Bradwell Linear issues from the Mentat Lisp kernel

(defpackage #:linear
  (:use #:cl)
  (:import-from #:mentat-kernel #:auth-secret)
  (:import-from #:mentat-http #:request #:obj #:jget #:parse-json
                #:http-error #:http-error-status #:http-error-body)
  (:export #:issue #:search-issues #:assigned-issues #:list-labels
           #:set-state #:set-description #:add-comment #:create-document
           #:download-attachment #:graphql
           #:query-field #:mutate #:connection-nodes)
  (:documentation "Read Bradwell Linear issues, and comment, edit descriptions or change status when Bob approves.

Results are JSON objects or vectors; extract fields with MENTAT-HTTP:JGET.
SEARCH-ISSUES takes :TEAM-KEY NIL for all teams and :INCLUDE-COMMENTS T.
ASSIGNED-ISSUES takes :state-types '(\"unstarted\") or :cycle t.

LINEAR:GRAPHQL is a read-only escape hatch; never send ad hoc mutations
through it. QUERY-FIELD, MUTATE and CONNECTION-NODES are building blocks
for the TASK skill.

Changes need Bob's approval of the exact action and text:
- SET-STATE: read the issue first and take EXPECTED and TARGET from its
  team's states; ask when the target is ambiguous.
- ADD-COMMENT refuses text you already posted on that issue.
- SET-DESCRIPTION: show Bob the whole new text; pass the description you
  read as OLD-DESCRIPTION (NIL when empty).
- A failed or timed-out change may still have happened: read the issue
  before retrying.
- Create issues only with TASK:CREATE-ISSUE or TASK:START.
- CREATE-DOCUMENT attaches a long-lived doc, such as a delivery plan, to
  its issue; show Bob the whole draft first.

DOWNLOAD-ATTACHMENT takes only a Linear upload URL from an issue or
comment. Show images with MENTAT-KERNEL:SHOW-IMAGE, delete the file when
done and never expose credentials."))

(in-package #:linear)

(defconstant +max-limit+ 100)
(defparameter *state-types* '("triage" "backlog" "unstarted" "started" "completed" "canceled"))

(defun require-text (text name)
  (unless (str:non-blank-string-p text)
    (error "Linear ~A must be a nonblank string." name)))

(defun check-limit (limit)
  (unless (typep limit `(integer 1 ,+max-limit+))
    (error "Linear issue limit must be an integer from 1 to ~D." +max-limit+)))

(defun connection-nodes (connection)
  "Return the nodes vector of CONNECTION, a GraphQL connection object.
Signal an error when Linear returned no nodes, so an API or schema failure
never reads as an empty result."
  (let ((nodes (jget connection "nodes")))
    (unless (and (vectorp nodes) (not (stringp nodes)))
      (error "Linear returned no nodes for the requested connection."))
    nodes))

(defun response-data (response)
  "Return RESPONSE's data object, signalling its first GraphQL error."
  (let ((errors (jget response "errors")))
    (when (and (vectorp errors) (plusp (length errors)))
      (error "Linear GraphQL error: ~A" (or (jget errors 0 "message") "unknown error"))))
  (let ((data (jget response "data")))
    (unless (hash-table-p data)
      (error "Linear returned no data."))
    data))

(defun response-field (response field)
  (let ((result (jget (response-data response) field)))
    (unless (hash-table-p result)
      (error "Linear returned no result for ~A." field))
    result))

(defun post (query variables)
  (handler-case
      (request :post "https://api.linear.app/graphql"
               :headers (list (cons "Authorization"
                                    (auth-secret :host "linear.app" :user "linear_api_key")))
               :json (obj "query" query "variables" variables))
    (http-error (condition)
      (error "Linear request failed (HTTP ~A)~@[: ~A~]" (http-error-status condition)
             (error-message (http-error-body condition))))))

(defun download-attachment (url)
  "Download URL from Linear uploads to a private temporary file.
Return a JSON object with path and bytes. Refuse redirects and other hosts."
  (let ((prefix "https://uploads.linear.app/"))
    (unless (and (stringp url) (> (length url) (length prefix))
                 (string= prefix url :end2 (length prefix))
                 (every (lambda (ch) (and (< 32 (char-code ch) 127)
                                          (not (find ch "\\#"))))
                        url))
      (error "Attachment URL must use https://uploads.linear.app/")))
  (multiple-value-bind (body status)
      (handler-case
          (request :get url :binary t :max-redirects 0
                   :headers (list (cons "Authorization"
                                        (auth-secret :host "linear.app" :user "linear_api_key"))))
        (http-error (condition)
          (error "Linear attachment download failed (HTTP ~D)." (http-error-status condition))))
    (unless (<= 200 status 299)
      (error "Linear attachment download failed (HTTP ~D)." status))
    (let (saved)
      (uiop:with-temporary-file (:stream out :pathname path :prefix "mentat-linear-attachment-"
                                 :element-type '(unsigned-byte 8) :keep saved)
        (sb-posix:chmod (namestring path) #o600)
        (write-sequence body out)
        :close-stream
        (setf saved t)
        (obj "path" (namestring path) "bytes" (length body))))))

(defun graphql (query &optional variables)
  "Run GraphQL QUERY with VARIABLES, a JSON object or NIL for none, and return
the whole data object.  Signal an error for HTTP and GraphQL failures.  Use it
only for reads."
  (response-data (post query (or variables (make-hash-table :test 'equal)))))

(defun query-field (query variables field)
  "Run GraphQL QUERY and return data.FIELD. Pass a JSON object for VARIABLES,
even with no variables: use (make-hash-table), not NIL. Unlike GRAPHQL,
QUERY-FIELD sends VARIABLES as supplied, and Linear rejects JSON null.
Signal an error for HTTP and GraphQL failures or a missing result."
  (response-field (post query variables) field))

(defun error-message (body)
  "Return the first GraphQL error message in the response BODY, if any."
  (let ((message (ignore-errors (jget (parse-json body) "errors" 0 "message"))))
    (and (stringp message) message)))

(defun mutate (query variables field)
  "Run mutation QUERY with VARIABLES and return the payload at data.FIELD.
Signal an error unless the payload reports success; a failed change may
still have happened, so read the issue before retrying."
  (let ((result (query-field query variables field)))
    (unless (eq (jget result "success") t)
      (error "Linear did not apply ~A; read the issue before retrying." field))
    result))

(defun issue (identifier)
  "Read an issue by IDENTIFIER, including its team's workflow state IDs."
  (require-text identifier "issue identifier")
  (query-field
   "query ($id: String!) {
      issue(id: $id) {
        id identifier title description url priority priorityLabel updatedAt
        state { id name type }
        assignee { name }
        project { id name }
        team { id key name states { nodes { id name type position } } }
      }
    }"
   (obj "id" identifier) "issue"))

(defun search-issues (term &key (team-key "BRA") include-comments (limit 25))
  "Search for TERM across assignees. TEAM-KEY NIL searches across all teams."
  (require-text term "search term")
  (when team-key (require-text team-key "team key"))
  (check-limit limit)
  (connection-nodes
   (query-field
    "query ($term: String!, $first: Int!, $comments: Boolean!, $filter: IssueFilter) {
       searchIssues(term: $term, first: $first, includeComments: $comments, filter: $filter) {
         nodes { identifier title url updatedAt state { name type } assignee { name } team { key } }
       }
     }"
    (let ((variables (obj "term" term "first" limit "comments" (not (null include-comments)))))
      (when team-key
        (setf (gethash "filter" variables) (obj "team" (obj "key" (obj "eq" team-key)))))
      variables)
    "searchIssues")))

(defun assigned-filter (state-types cycle)
  "Return the IssueFilter for STATE-TYPES and, when CYCLE, the active cycle."
  (unless (and (consp state-types) (ignore-errors (list-length state-types))
               (every (lambda (type) (member type *state-types* :test #'equal)) state-types))
    (error "Provide a nonempty list of Linear state types: ~{~A~^, ~}." *state-types*))
  (let ((filter (obj "state" (obj "type" (obj "in" (coerce state-types 'vector))))))
    (when cycle
      (setf (gethash "cycle" filter) (obj "isActive" (obj "eq" t))))
    filter))

(defun assigned-issues (&key (state-types nil state-types-p) cycle (limit 100))
  "List up to LIMIT issues assigned to the authenticated viewer in STATE-TYPES,
a list of Linear state types.  CYCLE true limits them to the active cycle.
STATE-TYPES defaults to backlog, unstarted and started, or to every type
with CYCLE."
  (check-limit limit)
  (connection-nodes
   (jget (query-field
          "query ($first: Int!, $filter: IssueFilter!) {
             viewer {
               assignedIssues(first: $first, filter: $filter) {
                 nodes {
                   id identifier title description url priority priorityLabel updatedAt
                   state { id name type } team { key name } project { id name }
                   cycle { number endsAt }
                 }
               }
             }
           }"
          (obj "first" limit
               "filter" (assigned-filter (cond (state-types-p state-types)
                                               (cycle *state-types*)
                                               (t '("backlog" "unstarted" "started")))
                                         cycle))
          "viewer")
         "assignedIssues")))

(defun list-labels (&key (team-key "BRA"))
  "List up to 250 labels for TEAM-KEY, including workspace labels."
  (require-text team-key "team key")
  (connection-nodes
   (query-field
    "query ($teamKey: String!) {
       issueLabels(first: 250, filter: { or: [{ team: { key: { eq: $teamKey } } },
                                             { team: { null: true } }] }) {
         nodes { id name isGroup parent { name } team { key } }
       }
     }"
    (obj "teamKey" team-key) "issueLabels")))

;;; Changes

(defun state-matches-p (state designator)
  "True when STATE has ID DESIGNATOR or, ignoring case, name DESIGNATOR."
  (or (equal (jget state "id") designator)
      (string-equal (jget state "name") designator)))

(defun find-state (states designator)
  "Return the one state in STATES that DESIGNATOR names."
  (let ((matches (remove-if-not (lambda (state) (state-matches-p state designator))
                                (coerce states 'list))))
    (unless (= 1 (length matches))
      (error "~:[No~;More than one~] workflow state matches ~S. States: ~{~A~^, ~}."
             matches designator
             (map 'list (lambda (state) (jget state "name")) states)))
    (first matches)))

(defun set-state (identifier expected target)
  "Move issue IDENTIFIER from state EXPECTED to state TARGET.
EXPECTED and TARGET are state names or IDs from the issue's team.  Refuse
when the issue is no longer in EXPECTED.  Return the issue's new state."
  (require-text expected "expected state")
  (require-text target "target state")
  (let* ((issue (issue identifier))
         (current (jget issue "state"))
         (state (find-state (jget issue "team" "states" "nodes") target)))
    (unless (state-matches-p current expected)
      (error "~A is in ~A, not ~A; refusing to change it." identifier (jget current "name") expected))
    (when (equal (jget state "id") (jget current "id"))
      (error "~A is already in ~A." identifier (jget current "name")))
    (jget (mutate "mutation ($id: String!, $stateId: String!) {
                     issueUpdate(id: $id, input: { stateId: $stateId }) {
                       success issue { identifier url state { id name type } }
                     }
                   }"
                  (obj "id" (jget issue "id") "stateId" (jget state "id"))
                  "issueUpdate")
          "issue")))

(defun same-description-p (current expected)
  "True when CURRENT and EXPECTED descriptions match, ignoring outer whitespace."
  (string= (str:trim (or current "")) (str:trim (or expected ""))))

(defun set-description (identifier old-description description)
  "Replace issue IDENTIFIER's description with DESCRIPTION, in Markdown.
OLD-DESCRIPTION is the description you read, or NIL when it was empty.
Refuse when the issue's description no longer matches it.  Return the issue."
  (require-text description "description")
  (let* ((issue (issue identifier))
         (current (jget issue "description")))
    (unless (same-description-p (and (stringp current) current) old-description)
      (error "~A's description changed since you read it; read it again." identifier))
    (when (same-description-p (and (stringp current) current) description)
      (error "~A already has this description." identifier))
    (jget (mutate "mutation ($id: String!, $description: String!) {
                     issueUpdate(id: $id, input: { description: $description }) {
                       success issue { identifier url updatedAt }
                     }
                   }"
                  (obj "id" (jget issue "id") "description" description)
                  "issueUpdate")
          "issue")))

(defun posted-before-p (comments body)
  "True when COMMENTS holds one of mine whose text is BODY."
  (some (lambda (comment)
          (and (eq (jget comment "user" "isMe") t)
               (string= (str:trim (or (jget comment "body") "")) (str:trim body))))
        comments))

(defun titled-before-p (documents title)
  "True when DOCUMENTS holds one titled TITLE, ignoring case and spacing."
  (some (lambda (document)
          (string-equal (str:trim (or (jget document "title") "")) (str:trim title)))
        documents))

(defun create-document (identifier title content)
  "Create a Linear document titled TITLE with Markdown CONTENT on issue
IDENTIFIER and return it. Refuse when the issue already has a document
with that title."
  (require-text identifier "issue identifier")
  (require-text title "document title")
  (require-text content "document content")
  (let ((issue (query-field "query ($id: String!) {
                               issue(id: $id) { id documents(first: 250) { nodes { title } } }
                             }"
                            (obj "id" identifier) "issue")))
    (when (titled-before-p (connection-nodes (jget issue "documents")) title)
      (error "~A already has a document titled ~S; refusing to create another."
             identifier title))
    (jget (mutate "mutation ($input: DocumentCreateInput!) {
                     documentCreate(input: $input) { success document { id title url } }
                   }"
                  (obj "input" (obj "issueId" (jget issue "id") "title" title
                                    "content" content))
                  "documentCreate")
          "document")))

(defun add-comment (identifier body)
  "Post BODY as a comment on issue IDENTIFIER and return the comment.
Refuse when you already posted the same text on that issue."
  (require-text identifier "issue identifier")
  (require-text body "comment body")
  (let ((issue (query-field "query ($id: String!) {
                               issue(id: $id) { id comments(first: 250) { nodes { body user { isMe } } } }
                             }"
                            (obj "id" identifier) "issue")))
    (when (posted-before-p (connection-nodes (jget issue "comments")) body)
      (error "You already posted this comment on ~A; refusing to post it again." identifier))
    (jget (mutate "mutation ($issueId: String!, $body: String!) {
                     commentCreate(input: { issueId: $issueId, body: $body }) {
                       success comment { id url createdAt }
                     }
                   }"
                  (obj "issueId" (jget issue "id") "body" body)
                  "commentCreate")
          "comment")))
