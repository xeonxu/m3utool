# Design

## Context

See `proposal.md` for the motivation. `m3u-xlsx:write-xlsx-items` currently passes tabular rows to `cl-excel:write-xlsx` with its default `overwrite-p` behavior, which creates a new workbook on each write. `cl-excel` can read and serialize all worksheets, but its serializer does not emit worksheet protection or original cell styles. A named-sheet save therefore drops protection from non-target worksheets too. The current protection helper also patches `xl/worksheets/sheet1.xml` regardless of the selected sheet.

## Goals / Non-Goals

**Goals:**

- For explicit named-sheet writes, replace the target worksheet data while preserving other worksheets' names and playlist cell data.
- Restore channel-ID protection and editable non-ID cells on every worksheet with a `channel-id` column after a named-sheet write.
- Preserve the existing no-name `Channel List` behavior and CLI option surface.

**Non-Goals:**

- Infer areas from `group-title`, add a mapping system, or add automatic sheet routing or UI selection.
- Guarantee preservation of workbook features outside the tabular worksheet data supported by `cl-excel` (for example drawings or charts).

## Decisions

1. **Use the workbook model for named writes to existing files.** Read the workbook, resolve the requested worksheet or add it if absent, clear and repopulate only that worksheet from the normalized table rows, then serialize the workbook object. This retains other worksheets and avoids stale rows on the target. For a new output file, keep the current fresh-workbook path. Keep the no-name path unchanged to retain its existing default behavior. Using `overwrite-p nil` with raw rows was considered but rejected because it overlays cells and does not clear rows left over from an older, longer target sheet.

2. **Restore protection across database worksheets.** After workbook serialization, identify each worksheet containing a reserved `channel-id` header using the reader's header normalization, determine that column independently, and apply worksheet protection to its actual XML part via workbook metadata and relationships. Add the unlocked cell style once and reuse it across protected worksheets. Reapplying from the column data was chosen over copying old protection/style XML because serialization rewrites style indices and removes worksheet protection.

3. **Keep the CLI contract unchanged.** `update --sheet` already supplies the same name when loading and writing the database. Fix the persistence boundary rather than adding region metadata or new options.

## Risks / Trade-offs

- **[Risk]** `cl-excel` reconstructs the workbook and drops unsupported OOXML features such as drawings or charts. **→ Mitigation:** scope preservation to worksheet names, tabular cell data, and m3utool's channel-ID protection/editability; test ordinary multi-sheet database workbooks.
- **[Risk]** Worksheet names and worksheet XML filenames are connected through workbook relationships, not a fixed `sheetN.xml` assumption. **→ Mitigation:** resolve the selected worksheet from workbook metadata and fail clearly if the target cannot be found.

## Migration Plan

No format migration is required. Existing workbooks are changed only when a named-sheet write runs. Other sheets already lost by earlier overwriting cannot be recovered. Rolling back the code restores the previous write behavior; it does not alter files until the next write.
