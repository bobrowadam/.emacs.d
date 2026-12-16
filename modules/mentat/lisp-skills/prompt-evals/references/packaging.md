# Package evaluated changes for review

Separate cleanup from behavior changes by commit. Keep related changes in one PR; ask before
splitting. Test each step prompt first, then same eval set per step. Give reviewers hand
tests and eval evidence tied to affected behavior, separate from general checks. Validate
cases on harness load; no *_test.py for evals in research-py CI.

For tool descriptions keep non-inferable behavior, routing and rules grounded in failures.
Drop implementation details. A removed rule is a test candidate, not proof of regression.
