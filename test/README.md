# Quickmarks Tests

This directory contains the test suite for the quickmarks package.

## Running Tests

### Using Make (Recommended)

```bash
# Run all tests
make test

# Run full CI pipeline (includes tests, linting, and documentation checks)
make ci
```

### Using Emacs Directly

```bash
# Run tests with emacs
emacs -batch -l test/run-tests.el -f ert-run-tests-batch-and-exit
```

### Using Eask

```bash
# Install development dependencies and run tests
eask install-deps --dev
eask test ert ./test/run-tests.el
```

## Test Structure

- `run-tests.el` - Main test runner that loads all test files
- `test-quickmarks.el` - Contains all the actual test cases

## Test Coverage

The test suite covers:

- Core quickmark lookup functions (`quickmarks-entry-by-name`, `quickmarks-url-by-name`, etc.)
- Link conversion from org-mode to quickmark entries
- File collection from org and markdown files
- **Org-roam database integration** (with and without org-roam available)
- **Combined entry collection** from both org-ql and org-roam sources
- Source directory detection
- Customization variables
- Org link insertion functionality

## Writing New Tests

When adding new functionality to quickmarks, please add corresponding tests:

1. Add test functions to `test-quickmarks.el` using the `ert-deftest` macro
2. Use descriptive test names starting with `quickmarks-test-`
3. Include helper functions for creating temporary test files when needed
4. Mock external dependencies using `cl-letf` when appropriate

Example test structure:

```elisp
(ert-deftest quickmarks-test-your-function ()
  "Test description."
  (should (equal (your-function "input") "expected-output")))
```