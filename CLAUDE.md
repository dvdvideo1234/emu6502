# CLAUDE.md - rules for working on emu6502

## Language

- Reply to the user in Bulgarian.

## Text encoding: CP1251

- All text files of the project are CP1251 (one byte per character, readable under Windows).
  New and edited files stay CP1251; keep CRLF line endings where the original has them.
- Python files start with `# -*- coding: cp1251 -*-` and open text files with `encoding='cp1251'`.
- Shell heredocs and most tools write UTF-8: convert such output to CP1251 before committing
  (`iconv -f utf-8 -t cp1251`), and never leave UTF-8 bytes in a file that declares cp1251.
- Characters missing from CP1251:
  - U+045D (Cyrillic i with grave, the standalone pronoun) -> U+0439 (short i). There is no
    other reading of the standalone word, so this is always the replacement.
  - arrow U+2192 -> `->`, minus sign U+2212 -> `-`; other symbols: a plain ASCII equivalent.
- This file itself is plain ASCII on purpose, so it reads the same in CP1251 and UTF-8.
- Binary files (.docx, .xlsx, .bin, .com) are not converted.

## Working with files

- Before overwriting one of the user's files, keep a copy with the suffix `.ORIG`.
- Do not write into the user's own computer folders unless asked.
- Files of ideas (such as `NVM65_IDEI.txt`) are append-only: never edit or delete existing text.

## Git

- Work in a separate branch and open a pull request; never push directly to the main branches.
- Do not rewrite published history (no force-push) unless asked.
- In sandboxed sessions GraphQL may be blocked: open pull requests with the REST API
  (`gh api repos/<owner>/<repo>/pulls -f title=... -f head=... -f base=...`).

## Checkpoints

- "CP!" (or the Bulgarian for "checkpoint") means: make a checkpoint (skill `cp`), labelled `CP_YYYY-MM-DD_HHMM`,
  with a summary .md (goal, done, decisions, files, open questions, next steps) and a copy of the working
  files. Never delete or overwrite the originals.

## This repository

- 6502 / W65C02 emulator in Free Pascal, plus a shared library and Python wrappers.
- Main branch: `main`.
- `nvm65/`: scripts that run NVM65 on the emulator (`fast6502.py`, `test_vm_fast.py`, `xrun65_fast.py`, ...);
  they read the NVM65 sources as CP1251 (`NVM65`, `EMU6502LIB` environment variables).
- Keep the CPU checks passing after changes: Klaus Dormann's functional test (NMOS and W65C02) and
  the decimal-mode test.
