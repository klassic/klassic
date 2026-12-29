## Changes to check before upgrading

- A match guard that reassigns a nullable subject can no longer make a later
  read of that variable appear safe. Bind the original value in the pattern.
  A pattern that binds one name twice now reports the second binding.
- The compiler reports a guarded arm hidden by an earlier unguarded pattern
  and a trailing arm after all cases of a closed type are covered.
- When all thread slots are in use, nested parallel operations finish on
  the available threads. An explicit `thread` call can handle the limit
  with `attempt`. An unhandled error still ends the program.
- On Windows, `clipboard()` and `setClipboard(text)` now retry briefly
  when another application has the clipboard open.
- Numeric string checks and conversions now agree about whitespace in literals
  and at run time. Only ASCII space and codes 9 through 13 are ignored.
- Typed CSV input reports malformed quotes. CSV output uses the first row's
  column order and reports missing or extra keys in later rows. Text cells
  accept the minimum signed 64-bit integer.
- Keep each table in `klassic.toml` under a single heading. Git packages cached
  by an older compiler need one `klassic fetch --locked` with access to the
  repositories. Preserve any local changes before replacing a cached package.

## Projects and testing

- Imports now follow the language's rules for comments and whitespace. The
  editor can resolve the same modules while the program is being edited.
- `klassic test` picks up tests with comments or spaces after the `@`.
  `--json` gives a machine-readable report and `--min-coverage 80` requires
  at least 80% line coverage.
- Build cache eviction skips unrelated files and active writes.
- `klassic build` refuses to overwrite its inputs. It finishes writing a new
  executable before replacing the previous one.
