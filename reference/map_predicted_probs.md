# Map FishSET Predicted Probabilities

Maps the predicted probabilities from of a FishSET model using either a
static ggplot map or an interactive leaflet map. Integrates directly
with FishSET project databases for data loading and saving.

## Usage

``` r
map_predicted_probs(
  project,
  fit_name,
  spat,
  zone_spat,
  obs_index = NULL,
  dat_center = TRUE,
  plot_type = "dynamic",
  output = "plot"
)
```

## Arguments

- project:

  Character string. Name of the project.

- fit_name:

  Character string. Name of the specific model fit saved in the
  project's 'ModelFit' table.

- spat:

  A spatial data file name or object containing information on fishery
  management or regulatory zones boundaries.

- zone_spat:

  Name of zone ID column in \`spat\`. Must match the zone IDs modeled in
  the probabilities.

- obs_index:

  Integer (Optional). If provided, maps the predicted probabilities for
  a specific observation (row). If \`NULL\` (default), maps the average
  predicted probability for each zone across all observations.

- dat_center:

  Logical, whether the static plot should center on the zones present in
  the model predictions (\`TRUE\`) or the entire spatial dataset
  (\`FALSE\`).

- plot_type:

  Type of plot output; dynamic (\`"dynamic"\`) using leaflet or static
  (\`"static"\`) using ggplot2.

- output:

  Output a \`"plot"\`, \`"table"\`, or both (\`"tab_plot"\`). Defaults
  to \`"plot"\`.
