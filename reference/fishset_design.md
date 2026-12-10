# Create FishSET Model Design Object

Constructs the design object required for discrete choice model fitting
within the FishSET framework. This function parses the model formula,
validates the formatted data, and generates the design matrix (X) and
choice vector (y). It handles both alternative-specific variables and
trip- or haul-specific variables (automatically creating interactions
with zone constants). This function also supports random parameters for
mixed logit models using (var \| group_id) syntax, which estimates how
sensitivity to var varies randomly across group_ids.

## Usage

``` r
fishset_design(
  formula,
  project,
  model_name,
  formatted_data_name,
  unique_obs_id,
  zone_id,
  catch_formula = NULL,
  price_var = NULL,
  random_dists = NULL,
  scale = FALSE,
  overwrite = FALSE
)
```

## Arguments

- formula:

  A two-part formula specifying the model structure (e.g.,
  `chosen ~ expected_catch + distance | income`). For random parameters,
  use the standard mixed model syntax:
  `chosen ~ var1 + (1 + var1 | group_id)`.

- project:

  Name of the project.

- model_name:

  Name for this specific model design instance.

- formatted_data_name:

  Name of the formatted data object to use. This must correspond to a
  name previously created by
  [`format_model_data`](format_model_data.md).

- unique_obs_id:

  Variable name in the dataset representing the unique observation
  identifier.

- zone_id:

  Variable name in the dataset representing the zone (alternative)
  identifier.

- catch_formula:

  A formula specifying the expected catch for an Expected Profit Model.

- price_var:

  Variable name in the dataset representing price. This input is only
  used for Expected Profit Models, and the price variable must be
  included in the formatted dataset created in the
  [`format_model_data`](format_model_data.md) function.

- random_dists:

  Optional. Named vector specifying the distribution for random
  parameters. (e.g., `c(distance = "lognormal", SST = "normal")`).
  Defaults to "normal".

- scale:

  Logical. Default = FALSE. If TRUE, numeric predictors in the design
  matrix (X) are centered and scaled (z-score normalization) before
  saving. Scaling factors are stored to allow unscaling of parameters
  after estimation. Recommended for numerical stability.

- overwrite:

  Logical. Default FALSE. If TRUE, overwrites an existing model design
  if `model_name` already exists in the project folder.

## Value

A list object of class 'fishset_design' containing the design matrices,
choice vector, and metadata. The list is saved as a compressed file in
the project folder.

## Details

The resulting design object is saved as a compressed file in the
'Models/ModelDesigns' folder, which is located inside the project
folder.

## Examples

``` r
if (FALSE) { # \dontrun{
# 1. Standard Conditional Logit
# "chosen" is ALWAYS the response, "expected_catch" and "distance" are site attributes.
fishset_design(
  formula = chosen ~ expected_catch + distance,
  project = "MyProject",
  model_name = "clogit_model1",
  formatted_data_name = "my_formatted_data",
  unique_obs_id = "haul_id",
  zone_id = "zone_id"
)

# 2. Zonal Logit with Alternative-Specific Constants (ASCs)
# Add the zone_id variable ("zone_id") to the formula to generate fixed effects.
fishset_design(
  formula = chosen ~ expected_catch + distance + zone_id,
  project = "MyProject",
  model_name = "zonal_logit_model1",
  formatted_data_name = "my_formatted_data",
  unique_obs_id = "haul_id",
  zone_id = "zone_id",
  scale = TRUE
) 

# 3. Zonal Logit with trip- or haul-specific variables
# Add the variable that does not vary across zones (e.g., vessel length) after the pipe ("|").
fishset_design(
  formula = chosen ~ expected_catch + distance | vessel_length,
  project = "MyProject",
  model_name = "zonal_logit_model2",
  formatted_data_name = "my_formatted_data",
  unique_obs_id = "haul_id",
  zone_id = "zone_id",
  scale = TRUE
)

# 4. Expected profit model - normal distribution
# The expected catch (catch_var in this example) does not vary across zones in this 
# example (e.g., vessel length).
fishset_design(
  formula = chosen ~ distance | catch_var,
  project = "MyProject",
  model_name = "epm1",
  formatted_data_name = "my_formatted_data",
  unique_obs_id = "haul_id",
  zone_id = "ZoneID",
  catch_formula = actual_catch ~ catch_var:ZoneID,
  price_var = "price_var",
  scale = TRUE
) 

# 5. Mixed Logit Model (Random Parameters)
# Use the standard mixed model syntax (var | group_id) to specify parameters
# that vary across groups. In this example, the effect of 'distance' varies 
# randomly across vessels, and we assign it a lognormal distribution.
fishset_design(
  formula = chosen ~ expected_catch + distance + (0 + distance | vessel_id),
  project = "MyProject",
  model_name = "mixed_logit1",
  formatted_data_name = "my_formatted_data",
  unique_obs_id = "haul_id",
  zone_id = "zone_id",
  random_dists = c(distance = "lognormal"),
  scale = TRUE
)
} # }
```
