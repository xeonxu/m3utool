# Tasks

## 1. Named Worksheet Data

- [x] 1.1 Update named-sheet writes to existing XLSX workbooks so the target worksheet is replaced or created without losing other worksheets; add focused XLSX tests for sequential named writes, target replacement, and preservation of other-sheet rows, and verify they pass.
- [x] 1.2 Document the manual `update --sheet` workflow and preservation of other worksheets in `README.org`; verify the documented command matches the existing CLI options.

## 2. Target Worksheet Protection

- [x] 2.1 Resolve worksheet XML parts by workbook metadata; reapply channel-ID protection and editable non-ID cell styles to every worksheet with a `channel-id` column; test each sheet's own ID column and verify ID cells are locked while other cells remain editable.

## 3. CLI Acceptance

- [x] 3.1 Extend the `update --sheet` integration test to target a non-first worksheet, assert the target's new record and the other worksheet's unchanged records, verify protection on both database worksheets, then run the focused Rove test.
- [x] 3.2 After the multi-sheet regression tests pass, mark TODO #11 DONE and verify its completion entry.
