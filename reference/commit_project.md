# Save (commit) the project's changes

Used after actions in the metawoRld app, so the Git history reads like a
log of the review. By default stages only recognized metawoRld project
files and tracked changes so unrelated untracked files dropped into the
folder are not accidentally committed. Does nothing if the project is
not a Git repository or nothing changed.

## Usage

``` r
commit_project(
  path = ".",
  message,
  all = FALSE,
  person = getOption("metawoRld.person")
)
```

## Arguments

- path:

  Project root.

- message:

  Commit message.

- all:

  Stage all untracked files in the repository (`git add -A`)? Defaults
  to `FALSE` (only recognized metawoRld project paths and updates to
  already-tracked files are staged).

- person:

  Optional person id used as Git author fallback if Git has no
  `user.email` configured.

## Value

`TRUE` if a commit was made, invisibly.
