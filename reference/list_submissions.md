# List submissions

List submissions

## Usage

``` r
list_submissions(path = ".", study_id = NULL, status = NULL, viewer = NULL)
```

## Arguments

- path:

  Project root.

- study_id:

  Only this study. Defaults to all.

- status:

  Only these statuses (`pending`, `accepted`, `rejected`, `superseded`).
  Defaults to all.

- viewer:

  Optional person id viewing the list. When set, pending submissions
  marked `blind: true` from other people are hidden unless `viewer` has
  the `arbiter` or `admin` role in `people.yml`.

## Value

A tibble with one row per submission.
