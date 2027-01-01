#' Create FishSET Model Design Object
#' 
#' Constructs the design object required for discrete choice model fitting within the FishSET 
#' framework. This function parses the model formula, validates the formatted data, and generates 
#' the design matrix (X) and choice vector (y). It handles both alternative-specific variables and 
#' trip- or haul-specific variables (automatically creating interactions with zone constants). 
#' This function also supports random parameters for mixed logit models using (var | group_id) 
#' syntax, which estimates how sensitivity to var varies randomly across group_ids.
#'
#' The resulting design object is saved as a compressed file in the 'Models/ModelDesigns' folder,
#' which is located inside the project folder.
#' 
#' @param formula A two-part formula specifying the model structure (e.g., 
#'   \code{chosen ~ expected_catch + distance | income}). For random parameters, use the 
#'   standard mixed model syntax: \code{chosen ~ var1 + (0 + var1 | group_id)}.
#' @param project Name of the project.
#' @param model_name Name for this specific model design instance.
#' @param formatted_data_name Name of the formatted data object to use. This must correspond to a 
#'   name previously created by \code{\link{format_model_data}}.
#' @param unique_obs_id Variable name in the dataset representing the unique observation 
#'   identifier.
#' @param zone_id Variable name in the dataset representing the zone (alternative) identifier.
#' @param catch_formula A formula specifying the expected catch for an Expected Profit Model.
#' @param price_var Variable name in the dataset representing price. This input is only used for
#'   Expected Profit Models, and the price variable must be included in the formatted dataset 
#'   created in the \code{\link{format_model_data}} function.
#' @param random_dists Optional. Named vector specifying the distribution for random parameters.
#'   (e.g., \code{c(distance = "lognormal", SST = "normal")}). Defaults to "normal".
#' @param scale Logical. Default = FALSE. If TRUE, numeric predictors in the design matrix (X) 
#'   are centered and scaled (z-score normalization) before saving. Scaling factors are stored to 
#'   allow unscaling of parameters after estimation. Recommended for numerical stability.
#' @param overwrite Logical. Default FALSE. If TRUE, overwrites an existing model design 
#'   if \code{model_name} already exists in the project folder.
#' 
#' @return A list object of class 'fishset_design' containing the design matrices, choice vector, 
#'   and metadata. The list is saved as a compressed file in the project folder.
#' 
#' @examples
#' \dontrun{
#' # 1. Standard Conditional Logit
#' # "chosen" is ALWAYS the response, "expected_catch" and "distance" are site attributes.
#' fishset_design(
#'   formula = chosen ~ expected_catch + distance,
#'   project = "MyProject",
#'   model_name = "clogit_model1",
#'   formatted_data_name = "my_formatted_data",
#'   unique_obs_id = "haul_id",
#'   zone_id = "zone_id"
#' )
#' 
#' # 2. Zonal Logit with Alternative-Specific Constants (ASCs)
#' # Add the zone_id variable ("zone_id") to the formula to generate fixed effects.
#' fishset_design(
#'   formula = chosen ~ expected_catch + distance + zone_id,
#'   project = "MyProject",
#'   model_name = "zonal_logit_model1",
#'   formatted_data_name = "my_formatted_data",
#'   unique_obs_id = "haul_id",
#'   zone_id = "zone_id",
#'   scale = TRUE
#' ) 
#'
#' # 3. Zonal Logit with trip- or haul-specific variables
#' # Add the variable that does not vary across zones (e.g., vessel length) after the pipe ("|").
#' fishset_design(
#'   formula = chosen ~ expected_catch + distance | vessel_length,
#'   project = "MyProject",
#'   model_name = "zonal_logit_model2",
#'   formatted_data_name = "my_formatted_data",
#'   unique_obs_id = "haul_id",
#'   zone_id = "zone_id",
#'   scale = TRUE
#' )
#' 
#' # 4. Expected profit model - normal distribution
#' # The expected catch (catch_var in this example) does not vary across zones in this 
#' # example (e.g., vessel length).
#' fishset_design(
#'   formula = chosen ~ distance | catch_var,
#'   project = "MyProject",
#'   model_name = "epm1",
#'   formatted_data_name = "my_formatted_data",
#'   unique_obs_id = "haul_id",
#'   zone_id = "ZoneID",
#'   catch_formula = actual_catch ~ catch_var:ZoneID,
#'   price_var = "price_var",
#'   scale = TRUE
#' ) 
#' 
#' # 5. Mixed Logit Model (Random Parameters)
#' # Use the standard mixed model syntax (var | group_id) to specify parameters
#' # that vary across groups. In this example, the effect of 'distance' varies 
#' # randomly across vessels, and we assign it a lognormal distribution.
#' fishset_design(
#'   formula = chosen ~ expected_catch + distance + (0 + distance | vessel_id),
#'   project = "MyProject",
#'   model_name = "mixed_logit1",
#'   formatted_data_name = "my_formatted_data",
#'   unique_obs_id = "haul_id",
#'   zone_id = "zone_id",
#'   random_dists = c(distance = "lognormal"),
#'   scale = TRUE
#' )
#' }
#' 
#' @export
#' @importFrom Formula Formula model.part
#' @importFrom stats as.formula model.matrix
#' @importFrom DBI dbConnect dbDisconnect dbExecute
#' @importFrom RSQLite SQLite
#' @importFrom data.table setDT setorderv setDF
#' @importFrom Matrix sparse.model.matrix
#' @importFrom methods as

fishset_design <- function(formula,
                           project,
                           model_name,
                           formatted_data_name,
                           unique_obs_id,
                           zone_id,
                           catch_formula = NULL,
                           price_var = NULL,
                           random_dists = NULL,
                           scale = FALSE,
                           overwrite = FALSE){
  
  # Setup and validate data -----------------------------------------------------------------------
  # Check if design file exists
  design_names <- tryCatch({
    model_design_list(project)
  }, error = function(cond) {
    list()
  })
  
  if (model_name %in% design_names) {
    if (!overwrite) {
      stop(paste0("Model design '", model_name,"' already exists. Enter a new model name, ",
                  "delete the old model design using remove_model_design(), ",
                  "or set overwrite = TRUE."))  
    } else {
      message(paste0("Note: Overwriting existing model design '", model_name, "'"))
    }
  }
  
  # Use qs2 for saving/loading if available - this will speed up the function
  use_qs2 <- requireNamespace("qs2", quietly = TRUE)
  # Load Formatted Data from nested Models/FormattedData
  project_dir <- file.path(locproject(), project)
  formatted_dir <- file.path(project_dir, "Models", "FormattedData")
  table_name <- paste0(project, "LongFormatData")
  file_name_qs2 <- paste0(table_name, ".qs2")
  file_name_rds <- paste0(table_name, ".rds")

  # Load formatted data table from flat files
  if (file.exists(file.path(formatted_dir, file_name_qs2))) {
    if (use_qs2) {
      full_lf_list <- qs2::qs_read(file.path(formatted_dir, file_name_qs2))
    } else {
      warning("A .qs2 file exists, but the qs2 package is not available. Falling back to .rds 
              if it exists.")
      if (file.exists(file.path(formatted_dir, file_name_rds))) {
        full_lf_list <- readRDS(file.path(formatted_dir, file_name_rds))
      } else {
        stop("Could not load formatted data. .qs2 file found but qs2 package missing, and 
             no .rds file exists.")
      }
    }

    
  } else if (file.exists(file.path(formatted_dir, file_name_rds))) {
    full_lf_list <- readRDS(file.path(formatted_dir, file_name_rds))
    
  } else {
    stop("Not able to load formatted data. Run format_model_data() prior to fishset_design().")
  }
  
  # Check that formatted data name exists
  if (!(formatted_data_name %in% names(full_lf_list))) {
    stop(paste0("Formatted data name not found in ", project,
                " files. Run format_model_data() first, or check formatted data names."))
  } 
  
  # Extract the specific dataframe
  data <- full_lf_list[[which(names(full_lf_list) == formatted_data_name)]]
  
  # Strip "units" class so Matrix::sparse.model.matrix() and scaling functions see plain numeric vectors
  for (col_nm in names(data)) {
    if (inherits(data[[col_nm]], "units")) {
      data[[col_nm]] <- as.numeric(data[[col_nm]])
    }
  }
  
  # Check that input args are available in data
  if (!all(c(unique_obs_id, zone_id) %in% names(data))) {
    stop("Specified 'unique_obs_id' or 'zone_id' columns not found in the dataset.")
  }
  
  # Sorting ---------------------------------------------------------------------------------------
  # Ensure data is ordered by observation, then by zone
  data.table::setDT(data) # Convert to data.table by reference
  data.table::setorderv(data, c(unique_obs_id, zone_id)) # Sort by reference
  data.table::setDF(data) # Convert back to data.frame
  
  # Force zone_id to a factor for correct dummy generation in formula
  data[[zone_id]] <- as.factor(data[[zone_id]])
  J_alts <- length(levels(data[[zone_id]]))
  
  # Check for random parameters (mixed logit syntax) ----------------------------------------------
  f_char <- paste(deparse(formula), collapse = " ")
  ranef_matches <- regmatches(f_char, gregexpr("\\([^)]+\\|[^)]+\\)", f_char))[[1]]
  
  has_random_effects <- length(ranef_matches) > 0
  group_id <- NULL
  X_random <- NULL
  random_dist_codes <- NULL
  
  if (has_random_effects) {
    ranef_inner <- gsub("^\\(|\\)$", "", ranef_matches[1])
    parts <- strsplit(ranef_inner, "\\|")[[1]]
    ranef_vars_str <- trimws(parts[1])
    group_id <- trimws(parts[2])
    
    # Strip random effect from main formula
    clean_f_char <- f_char
    for (rmatch in ranef_matches) clean_f_char <- sub(rmatch, "", clean_f_char, fixed = TRUE)
    clean_f_char <- gsub("\\s+", " ", clean_f_char)
    clean_f_char <- gsub("\\+\\s*\\|", "|", clean_f_char)
    clean_f_char <- gsub("\\+\\s*$", "", clean_f_char)
    clean_f_char <- gsub("\\~\\s*\\+", "~", clean_f_char)
    clean_f_char <- gsub("\\+\\s*\\+", "+", clean_f_char)
    
    formula <- as.formula(clean_f_char)
    
    if (!(group_id %in% names(data))) {
      stop(paste0("Group identifier '", group_id, "' specified in formula not found in data."))
    }
    
    X_random <- stats::model.matrix(as.formula(paste("~", ranef_vars_str)), data = data)
    
    # Map distributions (1 = Normal, 2 = Lognormal)
    ranef_names <- colnames(X_random)
    random_dist_codes <- rep(1, length(ranef_names))
    names(random_dist_codes) <- ranef_names
    
    if (!is.null(random_dists)) {
      for (v in names(random_dists)) {
        if (v %in% ranef_names) {
          random_dist_codes[v] <- switch(tolower(random_dists[[v]]),
                                         "normal" = 1, "lognormal" = 2, 1)
        }
      }
    }
  }
  
  # Formula parsing -------------------------------------------------------------------------------
  if (!inherits(formula, "formula")) formula <- as.formula(formula)
  F_formula <- Formula::Formula(formula) # Use Formula package to handle multi-part formulas
  
  # Create Y (chosen) -----------------------------------------------------------------------------
  y_frame <- Formula::model.part(F_formula, data = data, lhs = 1)
  y <- as.numeric(y_frame[[1]])
  
  # Validate Y is binary
  if (!all(y %in% c(0, 1))) stop("The choice variable (LHS of formula) must be binary (0/1).")

  # Create X matrices (discrete) ------------------------------------------------------------------
  # Initialize scalers list
  scalers <- list()
  
  # Process matrix helper function
  process_matrix <- function(f_str, data_source, do_scale, scale_name) {
    if (is.null(f_str)) return(NULL)
    # Check variables exist in data_source
    req_vars <- all.vars(as.formula(f_str))
    missing_vars <- setdiff(req_vars, names(data_source))
    if (length(missing_vars) > 0) {
      stop(paste0(
        "Model design failed. The following variable(s) specified in the formula are missing",
        " from the formatted data: '",
        paste(missing_vars, collapse = "', '"),
        "'. Check your formula or your format_model_data() output."
      ), call. = FALSE)
    }
    
    # Generate sparse matrix
    mat <- Matrix::sparse.model.matrix(as.formula(f_str), data = data_source)
    # Drop intercept
    if ("(Intercept)" %in% colnames(mat)) {
      mat <- mat[, -which(colnames(mat) == "(Intercept)"), drop = FALSE]
    }
    # Scale
    if (do_scale && ncol(mat) > 0) {
      # Scale calcs (mean and standard deviation) - handles sparse and dense matrices
      s <- rcpp_calc_scale_stats(mat)
      names(s$mu) <- colnames(mat)
      names(s$sd) <- colnames(mat)
      # Apply scale
      mat <- rcpp_apply_scale(mat, s$mu, s$sd)
      # Save scalers to list
      scalers[[scale_name]] <<- s
      # Ensure dgCMatrix
      if (!inherits(mat, "Matrix")) mat <- methods::as(mat, "dgCMatrix")
    }
    return(mat)
  }
  
  ### Formula part 1 ###
  rhs1_vars <- attr(terms(F_formula, lhs = 0, rhs = 1), "term.labels")
  if (length(rhs1_vars) == 0) {
    X1 <- NULL
  } else {
    f1_str <- paste("~", paste(rhs1_vars, collapse = " + "))
    X1 <- process_matrix(f1_str, data, scale, "X1")
  }
  
  ### Formula part 2 ###
  # Trip- or haul-specific variables
  has_part_2 <- length(F_formula)[2] > 1
  
  if (!has_part_2) {
    # If no zone-specific vars, X is just Part 1
    X_final <- X1
  } else {
    rhs2_vars <- attr(stats::terms(F_formula, lhs = 0, rhs = 2), "term.labels")
    X2_base <- process_matrix(paste("~", paste(rhs2_vars, collapse = " + ")), data, scale, "X2")
    zone_int <- as.integer(data[[zone_id]])
    X2_interacted <- rcpp_sparse_interaction(X2_base, zone_int, J_alts)
    var_names <- colnames(X2_base)
    zone_names <- levels(data[[zone_id]])[-1] 
    int_names <- as.vector(outer(zone_names, var_names, 
                                 function(z, v) paste0(v, ":", zone_id, z)))
    colnames(X2_interacted) <- int_names
    X_final <- if (is.null(X1)) X2_interacted else cbind(X1, X2_interacted)
  }
  
  # Process EPM components ------------------------------------------------------------------------
  epm_components <- list()
  if (!is.null(catch_formula)) {
    if (is.null(price_var)) stop(paste("If 'catch_formula' is provided, 'price_var' must also be",
                                       "specified"))
    if (!(price_var %in% names(data))) stop(paste("Price variable '", price_var,
                                                  "' not found in data."))
    
    # Parse catch formula
    if (!inherits(catch_formula, "formula")) catch_formula <- as.formula(catch_formula)
    catch_formula <- Formula::Formula(catch_formula) # Handle multi-part formulas
    
    # Validation check: ensure catch predictors are in the main formula
    catch_rhs_vars <- all.vars(catch_formula[[3]]) 
    catch_rhs_vars <- catch_rhs_vars[which(catch_rhs_vars!= zone_id)]
    # Extract RHS from utility formula
    util_rhs_vars <- all.vars(formula[[3]])
    
    # Check for missing variables
    missing_vars <- setdiff(catch_rhs_vars, util_rhs_vars)
    if (length(missing_vars) > 0) {
      stop(paste("EPM Validation Error: The following predictor(s) in 'catch_formula' are missing",
                 "from the main 'formula': ", paste(missing_vars, collapse = ", "),
                 ". \nIn EPMs, the expected catch component must be included in both formulas."))
    }
    
    # Extract continuous response (actual catch)
    tmp_catch <- stats::model.frame(catch_formula, data = data, na.action = na.pass)
    Y_catch <- stats::model.response(tmp_catch)
    
    # Extract catch predictors part 1
    rhs1_vars <- attr(stats::terms(catch_formula, lhs = 0, rhs = 1), "term.labels")
    if (length(rhs1_vars) == 0) {
      X1_catch <- NULL
    } else {
      f1_str <- paste("~", paste(rhs1_vars, collapse = " + "))
      X1_catch <- process_matrix(f1_str, data, scale, "X1_catch")
    }
    
    if ("(Intercept)" %in% colnames(X1_catch)) {
      X1_catch <- X1_catch[, -which(colnames(X1_catch) == "(Intercept)"), drop = FALSE]
    }
    
    # Trip- or haul-specific variables
    has_part_2 <- length(catch_formula)[2] > 1
    
    if (!has_part_2) {
      # If no zone-specific vars, X is just Part 1
      X_catch_final <- X1_catch
      
    } else {
      rhs2_vars <- attr(stats::terms(catch_formula, lhs = 0, rhs = 2), "term.labels")
      f2_str <- paste("~", paste(rhs2_vars, collapse = " + "))
      X2_catch_base <- process_matrix(f2_str, data, scale, "X2_catch")
      zone_int <- as.integer(data[[zone_id]])
      X2_catch_interacted <- rcpp_sparse_interaction(X2_catch_base, zone_int, J_alts)
      var_names <- colnames(X2_catch_base)
      zone_names <- levels(data[[zone_id]])[-1] 
      int_names <- as.vector(outer(zone_names, var_names, function(z, v) paste0(v, ":Zone", z)))
      colnames(X2_catch_interacted) <- int_names
      
      # Combine
      if (is.null(X1_catch)) {
        X_catch_final <- X2_catch_interacted
      } else {
        X_catch_final <- cbind(X1_catch, X2_catch_interacted)
      }
    }
    
    # Extract price vector
    price_vec <- data[[price_var]]
    
    # Magnitude scaling for EPM strictly to positive values
    if (scale) {
      # Power-of-10 divisor
      # Scale Y_catch
      y_max <- max(Y_catch, na.rm = TRUE)
      if (y_max > 10) {
        y_divisor <- 10^(floor(log10(y_max)))
        Y_catch <- Y_catch / y_divisor
        scalers$Y_catch_divisor <- y_divisor
      }
      
      # Scale price_vec
      p_max <- max(price_vec, na.rm = TRUE)
      if (p_max > 10) {
        p_divisor <- 10^(floor(log10(p_max)))
        price_vec <- price_vec / p_divisor
        scalers$price_divisor <- p_divisor
      }
    }
    
    epm_components <- list(
      Y_catch = Y_catch,
      X_catch = X_catch_final,
      price_vec = price_vec,
      catch_formula = catch_formula,
      is_epm = TRUE
    )
    
  } else {
    epm_components <- list(is_epm = FALSE)
  }
  
  # Package results -------------------------------------------------------------------------------
  design_obj <- list(
    y = y,
    X = X_final,
    formula = F_formula,
    epm = epm_components,
    scalers = scalers,
    random_effects = if (has_random_effects) list(
      X_random = X_random,
      group_id = group_id,
      dist_codes = random_dist_codes
    ) else NULL,
    # Metadata used by the fit function
    settings = list(
      project = project,
      model_name = model_name,
      formatted_data_name = formatted_data_name,
      unique_obs_id = unique_obs_id,
      zone_id = zone_id,
      # Dimensions
      N_obs = length(unique(data[[unique_obs_id]])), # Number of choices made
      J_alts = length(unique(data[[zone_id]])), # Number of alternatives
      K_vars = ncol(X_final) # Number of parameters
    ),
    # Store ids for post-estimation/prediction
    ids = list(
      obs = data[[unique_obs_id]],
      zone = data[[zone_id]],
      group = if (has_random_effects) data[[group_id]] else NULL
    )
  )
  
  class(design_obj) <- "fishset_design"
  
  # Save to nested Models/ModelDesigns folder
  project_dir <- file.path(locproject(), project)
  designs_dir <- file.path(project_dir, "Models", "ModelDesigns")

  # Create a new ModelDesigns folder in the project folder if it doesn't exist yet
  if (!dir.exists(designs_dir)) dir.create(designs_dir, recursive = TRUE)
  
  # Clean up any existing files with this name to prevent extension conflicts (.rds vs .qs2)
  if (overwrite) {
    unlink(file.path(designs_dir, paste0(model_name, ".rds")))
    unlink(file.path(designs_dir, paste0(model_name, ".qs2")))
  }
  
  # Soft dependency for qs2 package
  if (use_qs2) {
    file_name <- paste0(model_name, ".qs2")
    qs2::qs_save(design_obj, file = file.path(designs_dir, file_name))
  } else {
    # Fallback to standard RDS
    file_name <- paste0(model_name, ".rds")
    saveRDS(design_obj, file = file.path(designs_dir, file_name), compress = FALSE)
  }
  
  message("Design object saved to: ", file.path(designs_dir, file_name))

  # Log the function call -------------------------------------------------------------------------
  fishset_design_function <- list()
  fishset_design_function$functionID <- "fishset_design"
  fishset_design_function$args <- as.list(match.call())[-1]
  fishset_design_function$kwargs <- list()
  
  log_call(project, fishset_design_function)
}
