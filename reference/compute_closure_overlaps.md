# Identify model zones overlapped by an uploaded spatial file

Identify model zones overlapped by an uploaded spatial file

## Usage

``` r
compute_closure_overlaps(
  uploaded_files,
  zones,
  overlap_threshold,
  return_shape = FALSE
)
```

## Arguments

- uploaded_files:

  The data frame returned by a Shiny spatial \`fileInput\`.

- zones:

  An \`sf\` object with a \`second_location_id\` column.

- overlap_threshold:

  Minimum percentage of a zone that must be covered.

- return_shape:

  Whether to also return the cleaned uploaded spatial object.

## Value

A character vector of selected \`second_location_id\` values, or a list
containing the selected IDs and cleaned uploaded shape when
\`return_shape\` is \`TRUE\`.
