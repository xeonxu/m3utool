# Proposal

## Why

`m3utool` exposes named-sheet writes for manual regional workbooks, but each write currently recreates the XLSX workbook. Sequential writes therefore discard earlier sheets, and `update --sheet` can fail with `Sheet not found` instead of updating the selected region. The writer also protects `sheet1.xml` regardless of the selected sheet.

## What Changes

- Writing to a named worksheet in an existing workbook MUST preserve other worksheets and their channel records; create the named worksheet if it does not exist.
- After a named-sheet write, channel-ID protection MUST apply to the written worksheet and remain in effect on every other worksheet containing a `channel-id` column.
- Keep area selection manual through the existing sheet options. Do not infer regions from `group-title` or add automatic routing.

## Capabilities

### New Capabilities

None.

### Modified Capabilities

- `spreadsheet-interchange`: define preservation of non-target worksheets and channel-ID protection across all database worksheets after a named write.

## Impact

- `src/m3u-xlsx.lisp` and its `cl-excel` write integration.
- `tests/main.lisp` for named-sheet updates across an existing workbook.
- No CLI option or automatic region-detection changes.
