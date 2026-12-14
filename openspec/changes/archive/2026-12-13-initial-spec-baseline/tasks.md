# Tasks

## 1. Capture the baseline

- [x] 1.1 Save an exact copy of every current main spec under `baseline/openspec/specs/` and verify the snapshot contains nine capability files
- [x] 1.2 Add the dated snapshot manifest and verify it lists every source capability path

## 2. Pre-archive validation

- [x] 2.1 Run `openspec validate --all --no-interactive` and verify all current specs and this archive record validate

## Workflow follow-up

- Archive `initial-spec-baseline` with spec syncing skipped because the snapshot does not change current requirements.
- Run post-archive spec and archive validation; verify the dated archive retains all nine baseline spec files.
