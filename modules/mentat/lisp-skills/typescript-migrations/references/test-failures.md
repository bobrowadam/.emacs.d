# Diagnose test failures after a port

- Vitest constructor mocks with no calls: read the first stderr exception.
  A mock invoked with new needs a class or regular function, not an arrow.
- Effect tests: confirm the fiber reached the operation before asserting
  calls or advancing time.
