# vmTools 2.2.0

## Breaking against 2.1.0

- `unmark()` now stops if `comment` is empty, as `mark()` does. Previously it
  accepted `comment = ""`.
- `mark()`, `unmark()` and `delete_version_folders()` now stop if `user_entry` is
  `NULL`. Previously they wrote a log row with no comment.

## Bug Fixes

- `unmark()` now checks `user_entry` before it deletes a symlink. Previously it
  deleted the symlink first, so after a mistake in `user_entry` (e.g. a
  misspelled field name) the version log never got its `demote_<type>` row.
  Calling `unmark()` again did not add it.
- `mark()` and `unmark()` now check that they can write to the logs before they
  change a symlink. If not, they stop and name the log to fix.
- `mark()` no longer removes a version's old symlink (e.g. `latest`) when it cannot
  log the demotion of the previous `best`. It checks that log first too.
- `make_reports()` now lists a version log with no readable rows in
  `report_DISCREPANCIES.csv`. Previously it ignored a blank log and could crash on
  a garbage one.
- The tool now writes the correct `version_path` when it rebuilds a zero-byte
  version log. Previously the `create` row pointed to the `logs` subfolder.
- If a failed `unmark()` left a log without its `demote_<type>` row, mark the
  version again and then unmark it.



# vmTools 2.1.0

The tool now runs on Linux, macOS and Windows without admin rights, and a
user-defined symlink type is recorded in the root folder, so every user of the
root sees it.

## Breaking against CRAN 1.0.1

- Windows: roots must be on a local disk (e.g. `C:`). Network drives refuse
  junctions, so the tool stops at construction with a plain message. Run from
  Linux for roots on a network drive.
- The changes made in 2.0.0 also apply; see "Breaking from 1.0.0 to 2.0.0"
  under vmTools 2.0.1 below:
  - `SLT$new()`: `user_root_list` is now `root_list`, and
    `user_central_log_root` is now `central_log_root`
  - `SLT$new()`: `verbose` defaults to `FALSE` (was `TRUE`)
  - `SLT$return_dictionaries()` no longer returns the symlink type entries

## Breaking against 2.0.x (development versions, never on CRAN)

- `new_symlink_type()` is removed. Use
  `slt$update_symlink_registry(symlink_type, is_singleton, operation = "add")`.
- `get_symlink_registry()` now returns the four built-in types only. For a
  tool's full list use `slt$get_symlink_registry()`.
- Symlink type names must be lowercase.
- `SLC`: `get_common_symlink_types()` is now `get_symlink_types()` and returns
  every type any of its tools holds.
- `SLC$new()`: `verbose` now defaults to `TRUE` (was `FALSE`) and controls only
  the message sent when the tools hold different symlink types. The start-up
  summary moved to the new `verbose_startup` argument (default `FALSE`).
- `SLT$new(central_log_root = NULL)` passed explicitly now stops. Leave the
  argument out; the default is still the first root, `root_list[[1]]`.
- Vignette files renamed: `symlink_tool_vignette_intro` and
  `symlink_tool_vignette_technical` lose their `_v2` suffix.
- Windows: roots must be on a local disk (see above).

## Sunset notice

- Support for several roots on one `SLT` will likely be sunset in a future
  version. Prefer one tool per root. Until then a tool with several roots runs
  every safety check, and `SLT$new()` sends a one-line message when `root_list`
  has more than one root.

## User-defined symlink types are recorded in the root

- A symlink type you add is now stored in each root, in `.symlink_registry.csv`,
  so every R session and every user of the root works with the same types.
  See `vignette("user_defined_symlink_types", package = "vmTools")`.
- `slt$update_symlink_registry()` adds, updates or drops a type on a tool's
  roots; `update_symlink_disk_registry()` does the same for any root folder.
- `slt$get_symlink_registry()` lists a tool's types: the built-in types plus
  those in its roots' registry files.
- Read operations never write. `SLT$new()`, the roundups and
  `slt$get_symlink_registry()` work on a root you can only read. A missing
  registry file is created at the next `mark()`, `unmark()` or
  `delete_version_folders()`.
- The roots of one tool must agree on a type's `is_singleton`. If they do not,
  the tool stops and prints the call that fixes it.
- Changing a type's `is_singleton`, or dropping the type, is refused while
  symlinks of that type exist. The error prints the `unmark()` calls to run
  first.
- `SLC$roundup_all()` accepts any type one of its tools holds, and asks only
  the tools that hold it.

## Dangling symlinks

A dangling symlink is one that still exists after its version folder was
deleted by hand.

- `slt$roundup_dangling()` is new: it lists dangling symlinks across roots.
- `unmark()` removes a dangling symlink, by version name or by the link's own
  name (e.g. `best`). It writes a `remove_dangling_<type>` row to the central
  log only, with a comment prefixed `[vmTools auto]`. The deleted folder is
  never re-created.
- `mark()` checks the symlink's place before demoting anything. A dangling
  `best` or `latest` in the way is removed and logged; a real folder in the way
  stops the mark with nothing changed.
- The discrepancy report lists dangling tool symlinks as "tool symlink
  (shortcut) points to a missing folder".
- Dangling links are detected on Windows (junctions) as well as on Linux and
  macOS.

## Cross-platform symlinks

- New internal `R/links.R`: one link backend per operating system - symlinks on
  Linux and macOS, junctions on Windows. The tool no longer shells out to `ls`,
  `unlink` or `rm`.
- Windows no longer needs admin rights.
- `dir_supports_links(dir)` is exported: `TRUE` if a link round-trip works in
  `dir`. The constructor runs it on every root; call it yourself to check a
  folder first.
- The constructor no longer sets data.table threads - data.table's own default
  already respects the CPUs allocated to the job.
- Symlink registry entries no longer carry `ls_regex_fn`.
- Test suite runs on Linux, macOS and Windows CI.

## QOL Updates

- `make_new_version_folder()` returns the `version_name`
- New vignette, `vignette("user_defined_symlink_types", package = "vmTools")`.
  The intro and technical vignettes gain a section on Windows and present the
  tool as managing one root.

## Bug Fixes

- A symlink whose target folder was deleted by hand no longer crashes the tool
  (see Dangling symlinks above).
- A failed promotion can no longer leave the previous `best` or `latest`
  demoted with nothing marked in its place.
- `clean_path()` now drops a trailing slash (bare roots such as `/` and `C:/`
  are kept). Previously a trailing slash survived, which made symlink checks
  look through the link instead of at it.
- `utils` is now a declared import and every `utils` call is namespaced
  (`head`, `tail`, `capture.output`, `menu`, CSV readers/writers), so the tool
  works in sessions where `utils` is loaded but not attached.



# vmTools 2.0.2

## Bug Fixes

- Safe for many processes to instantiate `SLT` at once. The constructor no
  longer writes the central log; it is created on the first mark.
- All log and report writes are atomic (temp file + rename), so concurrent
  readers never see a partially written file.
- A log that is non-empty but unreadable now errors instead of being silently
  rebuilt (and its history lost). Zero-byte logs are still rebuilt.
- Passing a symlink name (`"latest"`, `"keep_<version>"`) as a `version_name`
  now resolves to the real folder it points to instead of silently doing nothing
  or logging under the wrong name.
- Symlink names are reserved: `make_new_version_folder()` refuses them, and a
  real folder sitting on one blocks marking and appears in the discrepancy
  report.
- Symlink lookup no longer matches other versions by suffix or treats `.` as a
  wildcard, so marking one version can no longer delete another's symlink.



# vmTools 2.0.1

Introduces user-defined symlink types: add a type of your own and use it through
the type-generic `mark()` and `roundup()` methods of the Symlink Tool and
Symlink Composer.

This section describes the feature as it works from 2.1.0 on. 2.0.1 added types
with `new_symlink_type()`, for one R session only; that function was removed in
2.1.0 (see above).

## Breaking from 1.0.0 to 2.0.0

Symlink Tool constructor args were shortened & clarified

- `SLT$new()` 
  - `user_root_list` is now `root_list`
  - `user_central_log_root` is now `central_log_root` and defaults to
    `root_list[[1]]` if none is provided for lazier startup.

Symlink Registry related changes

- `SLT$return_dictionaries()` no longer `returns DICT$symlink_types`, 
  `DICT$symlink_regex_extract`, or `DICT$symlink_registry`. The symlink type 
  registry (the record of all known types and their behaviour) is now read
  from the tool's roots
  - extend it with `slt$update_symlink_registry()`
  - read it with `slt$get_symlink_registry()`

## New Features

**Improved Vignettes**

See new, simplified vignette documents.


**Extensible symlink type registry**

```r
slt$update_symlink_registry("production", is_singleton = TRUE, operation = "add")
# One per root - promoting a new version demotes the previous one
slt$update_symlink_registry("flagged", is_singleton = FALSE, operation = "add")
# Many per root - flag several versions for QA review at once.
```

- Type definitions are stored in the root folder, in `.symlink_registry.csv`,
  so every R session and every user of the root works with the same types. A
  type added with `slt$update_symlink_registry()` takes effect at the tool's
  next call - no restart or object re-creation needed.
- `slt$update_symlink_registry(symlink_type, is_singleton, operation)` - the
  `is_singleton` flag controls the type's behaviour:
   - `TRUE` - one folder per root ("Highlander rule"). Promoting a new folder
     automatically demotes the previous holder. For superlatives like `"best"`
     or `"latest"`.
   - `FALSE` - many folders per root. For accumulating marks like `"keep"` or
     `"remove"`.
   - All derived patterns are generated automatically. Built-in types are locked
     ('best', 'latest', 'keep', 'remove').

**Type-generic `mark()` and `roundup()` on SLT**

- `slt$mark(symlink_type, version_name, user_entry)` - marks a version with any
  built-in or user-defined type.
- `slt$roundup(symlink_type, return_as)` - lists all symlinks of a given type
  across roots. Accepts any of the tool's types.
- Per-type methods (`mark_best()`, `roundup_keep()`, etc.) still work and are
  maintained indefinitely (see Superseded below).

**Type-generic `roundup_all()` on SLC**

- `slc$roundup_all(symlink_type)` - combines results across all Symlink 
  Composer tools for any type one of them holds. Replaces
  `roundup_all_symlinks()`.

**`return_as` pass-through on SLC aggregates**

- `slc$roundup_all_unmarked()` and `slc$roundup_all_by_date()` now accept
  `return_as = c("table", "version_name")`, matching the SLT equivalents.

## Superseded

The per-type methods below remain fully functional and are maintained
indefinitely. The type-generic equivalents are preferred for new code,
especially with user-defined types.

| Superseded | Replacement |
|---|---|
| `slt$mark_best()` | `slt$mark("best", ...)` |
| `slt$mark_latest()` | `slt$mark("latest", ...)` |
| `slt$mark_keep()` | `slt$mark("keep", ...)` |
| `slt$mark_remove()` | `slt$mark("remove", ...)` |
| `slt$roundup_best()` | `slt$roundup("best", return_as)` |
| `slt$roundup_latest()` | `slt$roundup("latest", return_as)` |
| `slt$roundup_keep()` | `slt$roundup("keep", return_as)` |
| `slt$roundup_remove()` | `slt$roundup("remove", return_as)` |


# vmTools 1.3.1

## Features:

`roundup_x()` functions

- New argument - `return_as = 'version_name'` returns a character vector of version names 
  instead of a full table of paths for easier automation. Full table remains the
  default return data structure.
  

# vmTools 1.3.0

## Features:

'Latest' symlink

- New methods to mark and roundup a 'latest' symlink that 
- Mechanically similar to 'best', just a different label
  - Singleton rule - only one 'latest' version can be marked at a time
  - A folder cannot simulataneously be 'latest' and any other symlink type

# vmTools 1.2.0

## Features:

Symlink Composer (SLC)

- New class that takes a list of Symlink Tools as its main argument.
- Use SLC to compose sets of e.g. "best" symlinks across multiple roots/projects.
  - Useful if you have various datasets that are all "best", produced at 
  different times, but all still "go together" in a meaningful way.
  - Currently supports all `roundup_x()` functions.

## Breaking:

Symlink Tool constructor args have changed

- SLT$new() 
  - user_root_list is now root_list
  - user_central_log_root is now central_log_root

# vmTools 1.1.0

`roundup_x()` family 

- now returns single table of paths, rather than list of tables by root_name
- tables have root_name column for clarity
- table are sorted by root_name and version_name

# vmTools 1.0.1 (2025-07-24)

Cran resubmission:

- Removed `/dontrun{}` examples and converted to tests.
- Removed `:::` instances (only those required for tests & vignettes remain).
- Added verbosity control to R/symlink_tool constructor.
  - All messaging comes through std_err stream.
  - Only print exceptions if verbose=FALSE.
- R/dir_tree() now has a return value.
- All options in vignettes now reset.
- There are no methods references to cite in the DESCRIPTION.
- All filesystem operations use tempdir().
  - Functions to not save to user filespace.
  - Removed default paths from vignette print functions.

# vmTools 1.0.0 (2025-06-20)

Updates:

- symlink_tool logs now save to 'logs' subdirectory
  - running reports moves existing legacy logs safely to subdirectories
- SLT made some processes lazier
  - init: if only one user_root is defined, central_log_root defaults to this folder
  - make_new_version_folder: finds a new version_name by default
- vignettes display code but do not evaluate on Windows without admin privileges
- all github CRAN checks passing



# vmTools 0.8.0 (2025-02-20)

Updates:

- Removed all lingering borrowed utilities
- Renamed symlink_tool public and private methods for consistency




# vmTools 0.7.0 (2025-01-30)

Updates:

- Removed purrr package dependency with simple utility function
- Renamed split_path internal function
- Added alternative csv reader options (utils::read.csv and utils::read.csv2)



# vmTools 0.6.0 (2025-01-14)

Update:

- Removed lubridate package dependency



# vmTools 0.5.0 (2025-01-14)

Update:

- Added basic tests



# vmTools 0.4.0 (2025-01-14)

Update:

- Removed DescTools package dependency



# vmTools 0.3.7 (2024-11-19)

Fixes:

- Vignette header fixed to build with package



# vmTools 0.3.6 (2024-11-19)

Update:

- Attempting folder creation writes a version log, even if the folder already exists
   - assumption: using the tool to attempt to create a folder assumes the user wants a log
- README updates



# vmTools 0.3.5 (2024-11-15)

Update:

- Logs and reports sort columns according to internal log schema before writing to disk.



# vmTools 0.3.4 (2024-10-16)

Bugfixes:

- deletions now write to central log



# vmTools 0.3.3 (2024-10-16)

Bugfixes:

- central log write bug



# vmTools 0.3.2 (2024-10-16)

Bugfixes:

- documented



# vmTools 0.3.1 (2024-10-16)

Bugfixes:

- extensive repairs to logs and reports
- allowances for mismatched logs on disk
   - user may choose for strict or flexible control when writing logs
   - reporting is flexible by default
- option for csv reader to suppress warnings (rely on tool's messaging)



# vmTools 0.3.0 (2024-10-15)

Several improvements for consistency and sensible defaults based on trial deployment.

## Logs

- Central log now gets all demotions (previously only promotions were recorded, but this can create confusion).
- Marked folders are no longer demoted and re-promoted if they are marked as the same folder type
   - Prevents log bloat.
   - Prevents confusion about when date-versions were elevated.

## Reports

- Main 'important versions' report has a sensible name.
- Report names are consolidated to private dictionaries.
- Reports are now sorted based on the `timestamp` field, which should keep all versions chronological based on when they were marked.

## Methods

- added `roundup_unmark()` method
   - Useful for finding folders that are not being tracked for easier bulk-removal.
- added `roundup_best()` method
   - Back-filling a conspicuously absent option - allows the tool to be used for systematic operations with the `best` version, instead of hand-building file paths.

## NEWS

- Added this file.



# vmTools 0.2.0

## Vignettes

Two written:

- one fully technical
- one scoped for new users



# vmTools 0.1.0

- Symlink tool is fully functional with basic tasks.
