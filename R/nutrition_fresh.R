#' Forage Resource Evaluation System for Habitat (FRESH)
#'
#' Computes the maximum suitable forage biomass that meets minimum digestible
#' energy and digestible protein concentration constraints for a generalist
#' herbivore, using linear programming.
#'
#' @param biomass_data Long-format data frame with one row per forage per
#'   patch.
#'   Required columns: `plant_id` (character), `biomass` (numeric, dry
#'   weight in `biomass_unit`; the total collected over the patch's `area`,
#'   not a density).
#'   Optional columns:
#'   * `patch_id` (character or factor) -- groups rows into patches; one LP
#'     is solved per patch. If absent, all rows are treated as a single
#'     patch and a warning is issued.
#'   * `plant_part` or `plant_phenology` (character) -- subdivides a species
#'     into parts with different nutritional values (e.g., leaves vs.
#'     twigs). Must match the column name used in `nutrition_data`. If
#'     absent in both tables, the join uses `plant_id` only.
#'   * `area` (numeric, m^2) -- total area the patch's biomass came from.
#'     Must be constant within a patch. If biomass is pooled across
#'     quadrats, use their combined area (e.g., 5 for five 1-m^2 quadrats).
#'     Biomass density is `biomass / area`, so doubling the area halves
#'     every biomass result. Overridden by the `area` argument if both are
#'     supplied.
#'   * `habitat_type` (integer, factor, or character) -- habitat
#'     classification for each row. If present, a `$habitat` element is
#'     added to the output with per-habitat-type summaries averaged across
#'     patches. Also propagated to the `$detail` output as a column.
#' @param nutrition_data Lookup data frame, one row per plant_id (and part).
#'   Required columns: `plant_id` (character), `de` (numeric, digestible
#'   energy in `de_unit`), `dp` (numeric, digestible protein in g/100 g of
#'   dry matter), `diet_proportion` (numeric, 0--1, the largest share of the
#'   diet the plant can make up). This is a cap, not the share observed in
#'   the diet: 1 means no cap, and 0 leaves the plant out. The cap applies
#'   to the whole plant (`plant_id`), adding up all of its parts or
#'   phenologies and SD groups. If a plant's rows have different caps, each
#'   part or phenology is held to its own cap and the plant's total to the
#'   largest one in `nutrition_data`. If the caps of the plants in a patch
#'   add up to less than 1, suitable biomass is 0, because those plants
#'   cannot make up a whole diet. The function stops if `diet_proportion`
#'   is blank (`NA`), below 0, or above 1 for any forage in `biomass_data`.
#'   Optional columns:
#'   * `plant_part` or `plant_phenology` (character) -- must match the
#'     column name used in `biomass_data`.
#'   * `sd_de` and `sd_dp` (numeric) -- standard deviations of `de` and
#'     `dp`, in the same units as `de` (`de_unit`) and `dp` (g/100 g).
#'     Both must be present or neither. If present, each forage is
#'     expanded into low/mid/high SD groups in the LP (proportions 0.16 /
#'     0.68 / 0.16 from the normal distribution), allowing partial
#'     inclusion of forages near a nutritional threshold. The mid group
#'     sits at the mean. The low and high groups sit at the average of the
#'     forage in their tails, about 1.53 SD below and above the mean, with
#'     values below 0 set to 0. The groups assume that energy and protein
#'     vary together: the high group gets both the high `de` and the high
#'     `dp`, and the low group gets both low values. If they do not vary
#'     together within a forage, suitable biomass can be too high when both
#'     requirements are limiting. Forages with `NA` SD values stay as a
#'     single (mean) group.
#' @param biomass_unit Unit of `biomass` column (dry weight). `"g"` (default)
#'   or `"kg"`.
#' @param de_unit Unit of `de`, `sd_de`, and `animal_de_req`. `"kj_g"`
#'   (default) or `"kcal_g"`. This is a label, not a conversion: `de`,
#'   `sd_de`, and any `animal_de_req` you supply must already be in this
#'   unit (1 kcal = 4.184 kJ). It only sets the default `animal_de_req` and
#'   the unit of the energy columns in the output.
#' @param dmi_unit Unit of `animal_dmi`. `"g_day"` (default) or `"kg_day"`.
#' @param output_area_unit Unit for output biomass densities, and the area
#'   that animal days refer to. One of `"kg_ha"` (default), `"g_m2"`,
#'   `"g_900m2"`, `"kg_m2"`, or `"g_ha"`. Animal days are per hectare for
#'   `"kg_ha"` and `"g_ha"`, per m^2 for `"g_m2"` and `"kg_m2"`, and per 900
#'   m^2 (one 30-m pixel) for `"g_900m2"`. Biomass is rounded to 2 decimals,
#'   or 5 for `"kg_m2"`.
#' @param area Scalar total area in m^2 that each patch's biomass came from,
#'   applied to every patch. If biomass is pooled across quadrats, use their
#'   combined area; doubling the area halves every biomass result. If
#'   supplied and `biomass_data` has an `area` column, the argument wins (with
#'   warning). At least one of the two must be present.
#' @param animal_de_req Minimum digestible energy concentration of the diet,
#'   in units matching `de_unit`. Scalar or numeric vector. Default 11.5
#'   kJ/g, or 2.75 kcal/g when `de_unit = "kcal_g"` (corresponding to a
#'   moderate-quality diet of roughly 60% dry matter digestibility for a
#'   generalist herbivore). When `animal_de_req`
#'   and `animal_dp_req` are both vectors they must be the same length, and
#'   each pair (`animal_de_req[i]`, `animal_dp_req[i]`) is a separate LP
#'   solve per patch, producing a separate row in `summary` and a separate
#'   set of rows in `detail`. A pair given more than once is solved
#'   once, with a warning. If one is scalar and the other is a vector,
#'   the scalar is recycled to match the vector's length.
#' @param animal_dp_req Minimum digestible protein concentration of the
#'   diet, in g/100g of dry matter. Scalar or numeric vector; recycling and
#'   vector behavior as described for `animal_de_req`. Default 7.5 (an
#'   intermediate value between body-maintenance and lactation requirements
#'   for a medium-sized cervid).
#' @param animal_dmi Daily dry matter intake, in units matching `dmi_unit`.
#'   Optional; if `NULL`, `animal_days_per_area` in the output is `NA`.
#' @param max_any_forage_prop Scalar in \[0, 1\]. Caps the proportion of any
#'   single plant (`plant_id`, summed across its parts or phenologies and SD
#'   groups) in the diet. Intended to enforce dietary diversity for
#'   generalist herbivores that cannot tolerate any single plant dominating
#'   their diet. Default 1 (no effect).
#' @param min_total_biomass Scalar >= 0, in `output_area_unit`. Subtracted
#'   from total suitable biomass before computing animal days. Acts as a
#'   foraging efficiency floor: below some biomass density, herbivores cannot
#'   forage profitably regardless of forage quality. Default 0 (no effect).
#' @param warnings Logical. If `TRUE` (default), warnings issued during the
#'   call are printed to the console as usual. If `FALSE`, they are
#'   suppressed from the console. Either way, all warning messages are
#'   collected and returned in the `warnings` element of the output object.
#'
#' @return An object of class `"fresh_output"`: a list with the following
#'   components.
#'   * `summary` -- a tibble with one row per patch x constraint pair.
#'     Columns: `patch_id`, `de_req`, `dp_req`, `total_biomass_available`,
#'     `suitable_biomass`, `pct_suitable_biomass`, `animal_days_per_area`,
#'     `mean_de_total`, `mean_dp_total`, `mean_de_suitable`,
#'     `mean_dp_suitable`, `n_forages_used`, `limiting_constraint`. A
#'     logical `infeasible` column is added only if at least one row was
#'     infeasible. `n_forages_used` counts the forages that the function
#'     selected some of, with each part or phenology of a plant counted
#'     separately. See Units below.
#'   * `detail` -- a tibble with one row per forage per patch per
#'     constraint pair (SD groups collapsed back to the biological forage).
#'     Columns: `patch_id`, `de_req`, `dp_req`, `plant_id`, `plant_part` or
#'     `plant_phenology` (if present in input), `habitat_type` (if present
#'     in input), `biomass_available`, `biomass_used`, `prop_used`,
#'     `prop_of_total`.
#'   * `habitat` -- a tibble with one row per habitat type x constraint
#'     pair, present only when `biomass_data` contains a `habitat_type`
#'     column. Columns: `habitat_type`, `de_req`, `dp_req`,
#'     `mean_total_biomass_per_area`, `mean_suitable_biomass_per_area`,
#'     `mean_de_total`, `mean_dp_total`, `mean_de_suitable`,
#'     `mean_dp_suitable`. Means are simple averages across patches where
#'     that habitat type occurs; patches where it is absent are excluded
#'     from the denominator.
#'   * `call` -- the matched call.
#'   * `inputs` -- a named list of the resolved argument values (units,
#'     area, constraints, and internal flags indicating whether
#'     nutritional variation and habitat summaries were active).
#'   * `data` -- a list with `biomass_data` and `nutrition_data` as supplied
#'     by the user.
#'   * `warnings` -- a character vector of warning messages issued during
#'     the call, or the string `"no warnings"` if none fired.
#'
#' `limiting_constraint` names what limited suitable biomass in a patch:
#' * `biomass`: all the forage was used, or no diet met the requirements and
#'   suitable biomass is 0.
#' * `de`: the diet is right at the energy requirement.
#' * `dp`: the diet is right at the protein requirement.
#' * `diet_cap`: a plant, or one of its phenologies or parts, is at its
#'   largest allowed share.
#'
#' If more than one applies, the first in this order is shown.
#'
#' If no diet in a patch meets both requirements, suitable biomass is 0.
#' Suitable biomass is `NA` only if the solver fails on a patch, and an
#' `infeasible` column is then added to the summary.
#'
#' @section Input checks:
#' The function stops and names the rows if any of these are found:
#' * In `biomass_data`: missing or negative `biomass` (0 is fine), or a
#'   missing `plant_part`, `plant_phenology`, or `habitat_type` when that
#'   column is present. Empty text counts as missing.
#' * In `nutrition_data`: missing or negative `de` or `dp`, negative `sd_de`
#'   or `sd_dp` (`NA` is fine), or a `diet_proportion` that is missing or
#'   outside 0 to 1. Only rows that `biomass_data` uses are checked. A
#'   missing `plant_part` or `plant_phenology` stops the function for any
#'   plant in `biomass_data`.
#'
#' @section Units:
#' Units of the output columns:
#' * Biomass (`total_biomass_available`, `suitable_biomass`,
#'   `biomass_available`, `biomass_used`, `mean_total_biomass_per_area`,
#'   `mean_suitable_biomass_per_area`): dry weight in `output_area_unit`.
#' * `animal_days_per_area`: days one animal could feed on the suitable
#'   biomass (above `min_total_biomass`), per hectare, m^2, or 900 m^2 as
#'   set by `output_area_unit`.
#' * Energy (`de_req`, `mean_de_total`, `mean_de_suitable`): `de_unit`, per
#'   gram of dry matter.
#' * Protein (`dp_req`, `mean_dp_total`, `mean_dp_suitable`): g/100 g of dry
#'   matter.
#' * `pct_suitable_biomass`: percent (0--100). `prop_used` (of the forage's
#'   available biomass) and `prop_of_total` (of the diet): proportions
#'   (0--1).
#'
#' @details
#' This implementation follows the linear-programming formulation of Hanley
#' et al. (2012) but departs from the original in the following ways:
#' * No summer-to-winter conversion. The function is season-agnostic; users
#'   pre-convert biomass and nutritional values for winter analysis.
#' * No snow submodel. The original derives snow depth from elevation,
#'   slope, aspect, and canopy cover; this is not implemented.
#' * No landscape/GIS application. Only stand-level analysis is supported.
#'   Each `patch_id` is solved independently.
#' * Nutritional variation uses normal-distribution probability mass for
#'   the low/mid/high SD groups (0.16 / 0.68 / 0.16) rather than the equal
#'   thirds (1/3 / 1/3 / 1/3) used by Hanley et al. The probability-based
#'   discretization is statistically consistent with the assumption of
#'   normality implied by reporting SDs in the first place. The low and
#'   high groups take the average value of their tails, about 1.53 SD from
#'   the mean, and the mid group takes the mean.
#' * `min_total_biomass` is specified in the user's chosen
#'   `output_area_unit` rather than fixed at kg/ha.
#'
#' @references
#' Hanley, T.A.; Spalinger, D.E.; Mock, K.J.; Weaver, O.L.; Harris, G.M. 2012.
#' Forage resource evaluation system for habitat--deer: an interactive deer
#' habitat model. Gen. Tech. Rep. PNW-GTR-858. Portland, OR: U.S. Department
#' of Agriculture, Forest Service, Pacific Northwest Research Station. 64 p.
#' \url{https://research.fs.usda.gov/treesearch/40300}
#'
#' @seealso \code{\link[lpSolve]{lp}} for the underlying linear-programming
#'   solver used internally.
#'
#' @export

fresh <- function(
    biomass_data,
    nutrition_data,
    biomass_unit = c('g', 'kg'),
    de_unit = c('kj_g', 'kcal_g'),
    dmi_unit = c('g_day', 'kg_day'),
    output_area_unit = c('kg_ha', 'g_m2', 'g_900m2', 'kg_m2', 'g_ha'),
    area = NULL,
    animal_de_req = if (de_unit == 'kcal_g') 2.75 else 11.5,
    animal_dp_req = 7.5,
    animal_dmi = NULL,
    max_any_forage_prop = 1,
    min_total_biomass = 0,
    warnings = T
) {

  # ----------------------------------------------------------------------------------------------------------------------
  # warning collection setup
  # ----------------------------------------------------------------------------------------------------------------------

  #1) every warning() call below is intercepted by withCallingHandlers(); messages
  # are appended to `warning_log` and either re-issued (warnings = T) or muffled
  # (warnings = F); the final log is attached to the output object regardless
  warning_log <- character()
  collect_warning <- function(w) {
    warning_log <<- c(warning_log, conditionMessage(w))
    if (!isTRUE(warnings)) invokeRestart('muffleWarning')
  }

  out <- withCallingHandlers(
    {

      # ----------------------------------------------------------------------------------------------------------------------
      # argument matching and scalar validation
      # ----------------------------------------------------------------------------------------------------------------------

      #1) capture the call and match unit arguments
      call <- match.call()
      biomass_unit <- match.arg(arg = biomass_unit)
      de_unit <- match.arg(arg = de_unit)
      dmi_unit <- match.arg(arg = dmi_unit)
      output_area_unit <- match.arg(arg = output_area_unit)

      #2) require data frames
      if (!is.data.frame(biomass_data)) {
        stop('`biomass_data` must be a data frame.',
             call. = F)
      }

      if (!is.data.frame(nutrition_data)) {
        stop('`nutrition_data` must be a data frame.',
             call. = F)
      }

      #3) require numeric, NA-free constraint requirement vectors
      n_de <- length(animal_de_req)
      n_dp <- length(animal_dp_req)

      if (!is.numeric(animal_de_req) || any(is.na(animal_de_req))) {
        stop('`animal_de_req` must be numeric with no NA values.',
             call. = F)
      }

      if (!is.numeric(animal_dp_req) || any(is.na(animal_dp_req))) {
        stop('`animal_dp_req` must be numeric with no NA values.',
             call. = F)
      }

      #4) recycle scalar to vector if one is scalar and the other a vector; error
      # only when both are vectors of different (and non-1) lengths
      if (n_de != n_dp) {
        if (n_de == 1) {
          animal_de_req <- rep(x = animal_de_req, times = n_dp)
        } else if (n_dp == 1) {
          animal_dp_req <- rep(x = animal_dp_req, times = n_de)
        } else {
          stop(
            '`animal_de_req` and `animal_dp_req` must be the same length, or ',
            'one of them must be scalar.',
            call. = F
          )
        }
      }

      #5) solve each requirement pair once, keeping the first of any repeats
      repeated <- duplicated(data.frame(de = animal_de_req, dp = animal_dp_req))
      if (any(repeated)) {
        pair_names <- paste0('(', animal_de_req, ', ', animal_dp_req, ')')
        warning(
          'These (`animal_de_req`, `animal_dp_req`) pairs were given more than ',
          'once and will be solved once: ',
          paste(unique(pair_names[repeated]), collapse = ', '), '.',
          call. = F
        )
        animal_de_req <- animal_de_req[!repeated]
        animal_dp_req <- animal_dp_req[!repeated]
      }

      #6) require a scalar diversity cap in [0, 1]
      if (length(max_any_forage_prop) != 1 ||
          !is.numeric(max_any_forage_prop) ||
          is.na(max_any_forage_prop) ||
          max_any_forage_prop < 0 ||
          max_any_forage_prop > 1) {
        stop('`max_any_forage_prop` must be a scalar in [0, 1].',
             call. = F)
      }

      #7) require a non-negative scalar biomass floor
      if (length(min_total_biomass) != 1 ||
          !is.numeric(min_total_biomass) ||
          is.na(min_total_biomass) ||
          min_total_biomass < 0) {
        stop('`min_total_biomass` must be a non-negative scalar.',
             call. = F)
      }

      #8) require a positive scalar area when supplied
      if (!is.null(area)) {
        if (length(area) != 1 || !is.numeric(area) ||
            is.na(area) || area <= 0) {
          stop('`area` must be a positive non-zero scalar.',
               call. = F)
        }
      }

      #9) require a positive scalar dry matter intake when supplied
      if (!is.null(animal_dmi)) {
        if (length(animal_dmi) != 1 || !is.numeric(animal_dmi) ||
            is.na(animal_dmi) || animal_dmi <= 0) {
          stop('`animal_dmi` must be a positive scalar or NULL.',
               call. = F)
        }
      }

      # ----------------------------------------------------------------------------------------------------------------------
      # required columns and part/phenology key resolution
      # ----------------------------------------------------------------------------------------------------------------------

      #1) require the biomass_data columns
      missing_b <- setdiff(x = c('plant_id', 'biomass'), y = names(biomass_data))

      if (length(missing_b) > 0) {
        stop(
          '`biomass_data` is missing required columns: ',
          paste(missing_b, collapse = ', '),
          '.', call. = F
        )
      }

      #2) require the nutrition_data columns
      missing_n <- setdiff(x = c('plant_id', 'de', 'dp', 'diet_proportion'),
                           y = names(nutrition_data))

      if (length(missing_n) > 0) {
        stop(
          '`nutrition_data` is missing required columns: ',
          paste(missing_n, collapse = ', '),
          '.', call. = F
        )
      }

      #3) type-check the required biomass_data columns
      if (!is.character(biomass_data$plant_id) &&
          !is.factor(biomass_data$plant_id)) {
        stop('`biomass_data$plant_id` must be character or factor.',
             call. = F)
      }

      if (!is.numeric(biomass_data$biomass)) {
        stop('`biomass_data$biomass` must be numeric.',
             call. = F)
      }

      #4) type-check the required nutrition_data columns
      if (!is.character(nutrition_data$plant_id) &&
          !is.factor(nutrition_data$plant_id)) {
        stop('`nutrition_data$plant_id` must be character or factor.',
             call. = F)
      }

      for (col in c('de', 'dp', 'diet_proportion')) {
        if (!is.numeric(nutrition_data[[col]])) {
          stop('`nutrition_data$', col, '` must be numeric.',
               call. = F)
        }
      }

      #5) type-check the optional biomass_data columns when present
      if ('patch_id' %in% names(biomass_data)) {
        if (!is.character(biomass_data$patch_id) &&
            !is.factor(biomass_data$patch_id)) {
          stop('`biomass_data$patch_id` must be character or factor.',
               call. = F)
        }
      }

      if ('area' %in% names(biomass_data) &&
          !is.numeric(biomass_data$area)) {
        stop('`biomass_data$area` must be numeric.',
             call. = F)
      }

      if ('habitat_type' %in% names(biomass_data)) {
        if (!is.integer(biomass_data$habitat_type) &&
            !is.numeric(biomass_data$habitat_type) &&
            !is.factor(biomass_data$habitat_type) &&
            !is.character(biomass_data$habitat_type)) {
          stop(
            '`biomass_data$habitat_type` must be integer, numeric, factor, ',
            'or character.', call. = F
          )
        }
      }

      #6) type-check the optional nutrition_data SD columns when present
      for (col in c('sd_de', 'sd_dp')) {
        if (col %in% names(nutrition_data) &&
            !is.numeric(nutrition_data[[col]])) {
          stop('`nutrition_data$', col, '` must be numeric.',
               call. = F)
        }
      }

      #7) resolve the part/phenology column name; must be consistent across tables
      b_part_col <- intersect(x = c('plant_part', 'plant_phenology'),
                              y = names(biomass_data))
      n_part_col <- intersect(x = c('plant_part', 'plant_phenology'),
                              y = names(nutrition_data))

      if (length(b_part_col) > 1 || length(n_part_col) > 1) {
        stop(
          'A table contains both `plant_part` and `plant_phenology`. Use one.',
          call. = F
        )
      }

      if (length(b_part_col) != length(n_part_col) ||
          (length(b_part_col) == 1 && b_part_col != n_part_col)) {
        stop(
          '`biomass_data` and `nutrition_data` must use the same part/phenology ',
          'column name (or neither).',
          call. = F
        )
      }

      part_col <- if (length(b_part_col) == 1) b_part_col else NULL
      join_keys <- c('plant_id', part_col)

      #8) type-check the active part/phenology column
      if (!is.null(part_col)) {
        if (!is.character(biomass_data[[part_col]]) &&
            !is.factor(biomass_data[[part_col]])) {
          stop('`biomass_data$', part_col, '` must be character or factor.',
               call. = F)
        }
        if (!is.character(nutrition_data[[part_col]]) &&
            !is.factor(nutrition_data[[part_col]])) {
          stop('`nutrition_data$', part_col, '` must be character or factor.',
               call. = F)
        }
      }

      #9) require nutrition_data to be unique on the join keys
      if (anyDuplicated(nutrition_data[, join_keys, drop = F])) {
        stop(
          '`nutrition_data` has duplicate rows on the join key(s): ',
          paste(join_keys, collapse = ', '), '.', call. = F
        )
      }

      #10) treat factor plant names as text, so levels with no rows have no effect
      biomass_data$plant_id <- as.character(biomass_data$plant_id)
      nutrition_data$plant_id <- as.character(nutrition_data$plant_id)

      # ----------------------------------------------------------------------------------------------------------------------
      # patch id handling
      # ----------------------------------------------------------------------------------------------------------------------

      #1) supply a single patch when absent; relabel NA patch ids as "unknown"
      if (!'patch_id' %in% names(biomass_data)) {
        warning(
          '`biomass_data` has no `patch_id` column; assuming all rows belong ',
          'to one patch.',
          call. = F
        )
        biomass_data$patch_id <- 'patch_1'
      } else if (any(is.na(biomass_data$patch_id))) {
        n_na <- sum(is.na(biomass_data$patch_id))
        warning(
          n_na, ' row(s) in `biomass_data` have NA `patch_id` values; ',
          "these will be grouped together as patch \"unknown\".",
          call. = F
        )
        # coerce factors to character before assignment to avoid level mismatch
        if (is.factor(biomass_data$patch_id)) {
          biomass_data$patch_id <- as.character(biomass_data$patch_id)
        }
        biomass_data$patch_id[is.na(biomass_data$patch_id)] <- 'unknown'
      }

      #2) drop factor levels with no rows, so patches filtered out beforehand are
      # skipped
      if (is.factor(biomass_data$patch_id)) {
        biomass_data$patch_id <- droplevels(biomass_data$patch_id)
      }

      # ----------------------------------------------------------------------------------------------------------------------
      # missing part/phenology check
      # ----------------------------------------------------------------------------------------------------------------------

      #1) error on blank parts or phenologies, in biomass_data and in the
      # nutrition_data rows of plants that biomass_data uses
      if (!is.null(part_col)) {
        bad_part <- is_blank(biomass_data[[part_col]])
        if (any(bad_part)) {
          stop_rows(
            paste0('`', part_col, '` is missing (NA or empty) in these ',
                   '`biomass_data` rows:'),
            biomass_data[bad_part, c('patch_id', join_keys), drop = F]
          )
        }
        bad_part <- is_blank(nutrition_data[[part_col]]) &
          as.character(nutrition_data$plant_id) %in%
          as.character(biomass_data$plant_id)
        if (any(bad_part)) {
          stop_rows(
            paste0('`', part_col, '` is missing (NA or empty) in these ',
                   '`nutrition_data` rows:'),
            nutrition_data[bad_part, join_keys, drop = F]
          )
        }
      }

      # ----------------------------------------------------------------------------------------------------------------------
      # anti-join check
      # ----------------------------------------------------------------------------------------------------------------------

      #1) build join-key strings for both tables
      b_key <- do.call(what = paste, args = c(biomass_data[, join_keys, drop = F],
                                              sep = '\r'))
      n_key <- do.call(what = paste, args = c(nutrition_data[, join_keys, drop = F],
                                              sep = '\r'))

      #2) error on any biomass_data row with no nutrition_data match
      unmatched <- biomass_data[!b_key %in% n_key, , drop = F]
      if (nrow(unmatched) > 0) {
        n_unmatched <- nrow(unmatched)
        show <- utils::head(x = unmatched, n = 20)
        msg <- paste0(
          'The following `biomass_data` rows have no match in `nutrition_data`:\n',
          paste(utils::capture.output(print(show)), collapse = '\n')
        )
        if (n_unmatched > 20) {
          msg <- paste0(msg, '\n(... ', n_unmatched - 20, ' more rows)')
        }
        stop(msg, call. = F)
      }

      # ----------------------------------------------------------------------------------------------------------------------
      # diet proportion check
      # ----------------------------------------------------------------------------------------------------------------------

      #1) error on blank or out-of-range caps, only for forages in biomass_data
      used <- n_key %in% b_key
      cap <- nutrition_data$diet_proportion
      bad_cap <- used & (is.na(cap) | cap < 0 | cap > 1)
      if (any(bad_cap)) {
        stop_rows(
          paste0(
            '`diet_proportion` must be between 0 and 1, and not blank (NA), for ',
            'every forage in `biomass_data`. Use 1 for no cap and 0 to leave a ',
            'forage out. Fix these `nutrition_data` rows:'
          ),
          nutrition_data[bad_cap, c(join_keys, 'diet_proportion'), drop = F]
        )
      }

      # ----------------------------------------------------------------------------------------------------------------------
      # missing and negative value checks
      # ----------------------------------------------------------------------------------------------------------------------

      #1) error on missing or negative biomass (zero is fine)
      bad_bio <- is.na(biomass_data$biomass) | biomass_data$biomass < 0
      if (any(bad_bio)) {
        stop_rows(
          '`biomass` is missing (NA) or negative in these `biomass_data` rows:',
          biomass_data[bad_bio, c('patch_id', join_keys, 'biomass'), drop = F]
        )
      }

      #2) error on missing or negative de/dp, only for forages in biomass_data
      bad_nut <- used & (
        is.na(nutrition_data$de) | nutrition_data$de < 0 |
          is.na(nutrition_data$dp) | nutrition_data$dp < 0
      )
      if (any(bad_nut)) {
        stop_rows(
          '`de` or `dp` is missing (NA) or negative in these `nutrition_data` rows:',
          nutrition_data[bad_nut, c(join_keys, 'de', 'dp'), drop = F]
        )
      }

      #3) error on negative SDs; a blank SD keeps the forage as a single group
      sd_cols <- intersect(x = c('sd_de', 'sd_dp'), y = names(nutrition_data))
      bad_sd <- used & rowSums(
        x = as.data.frame(nutrition_data)[, sd_cols, drop = F] < 0, na.rm = T
      ) > 0
      if (any(bad_sd)) {
        stop_rows(
          '`sd_de` or `sd_dp` is negative in these `nutrition_data` rows:',
          nutrition_data[bad_sd, c(join_keys, sd_cols), drop = F]
        )
      }

      # ----------------------------------------------------------------------------------------------------------------------
      # missing habitat type check
      # ----------------------------------------------------------------------------------------------------------------------

      #1) error on blank habitat types when the column is present
      if ('habitat_type' %in% names(biomass_data)) {
        bad_hab <- is_blank(biomass_data$habitat_type)
        if (any(bad_hab)) {
          stop_rows(
            '`habitat_type` is missing (NA or empty) in these `biomass_data` rows:',
            biomass_data[bad_hab, c('patch_id', join_keys, 'habitat_type'), drop = F]
          )
        }
      }

      # ----------------------------------------------------------------------------------------------------------------------
      # area resolution
      # ----------------------------------------------------------------------------------------------------------------------

      #1) the area argument wins over an area column when both are supplied
      has_area_col <- 'area' %in% names(biomass_data)

      if (!is.null(area) && has_area_col) {
        warning(
          '`area` argument supplied; `area` column in `biomass_data` will be ',
          'ignored.',
          call. = F
        )
        biomass_data$area <- NULL
        has_area_col <- F
      }

      #2) require at least one of the argument or column
      if (is.null(area) && !has_area_col) {
        stop(
          'Either the `area` argument or an `area` column in `biomass_data` ',
          'must be supplied.',
          call. = F
        )
      }

      #3) build per-patch area, checking constancy within each patch when from column
      if (!is.null(area)) {
        patch_area <- data.frame(
          patch_id = unique(biomass_data$patch_id),
          area_m2 = area,
          stringsAsFactors = F
        )
      } else {
        # check constancy of area within each patch
        n_unique <- tapply(X = biomass_data$area, INDEX = biomass_data$patch_id,
                           FUN = function(x) length(unique(stats::na.omit(x))))
        bad <- names(n_unique)[n_unique > 1]
        if (length(bad) > 0) {
          stop(
            'The `area` column varies within patch(es): ',
            paste(bad, collapse = ', '),
            '. Area must be constant within patch.',
            call. = F
          )
        }
        patch_area <- data.frame(
          patch_id = names(n_unique),
          area_m2 = vapply(
            X = split(x = biomass_data$area, f = biomass_data$patch_id),
            FUN = function(x) stats::na.omit(x)[1],
            FUN.VALUE = numeric(1)
          ),
          stringsAsFactors = F
        )
        if (any(is.na(patch_area$area_m2) | patch_area$area_m2 <= 0)) {
          stop(
            '`area` column contains non-positive or all-NA values for some patches.',
            call. = F
          )
        }
      }

      # ----------------------------------------------------------------------------------------------------------------------
      # sd column handling
      # ----------------------------------------------------------------------------------------------------------------------

      #1) require both sd columns or neither, then set the variation flag
      has_sd_de <- 'sd_de' %in% names(nutrition_data)
      has_sd_dp <- 'sd_dp' %in% names(nutrition_data)

      if (has_sd_de != has_sd_dp) {
        stop(
          'Both `sd_de` and `sd_dp` columns must be present in `nutrition_data`, ',
          'or neither.', call. = F
        )
      }

      use_variation <- has_sd_de && has_sd_dp

      # ----------------------------------------------------------------------------------------------------------------------
      # join, internal unit conversion, and sd group expansion
      # ----------------------------------------------------------------------------------------------------------------------

      #1) join nutrition onto biomass and convert biomass to internal grams
      joined <- merge(x = biomass_data, y = nutrition_data,
                      by = join_keys, all.x = T, sort = F)

      biomass_to_g <- if (biomass_unit == 'kg') 1000 else 1
      joined$biomass_g <- joined$biomass * biomass_to_g

      #2) attach per-patch area and compute internal density in g/m^2
      joined <- merge(x = joined, y = patch_area, by = 'patch_id', sort = F)
      joined$density_g_m2 <- joined$biomass_g / joined$area_m2

      #3) convert dry matter intake to internal g/day
      dmi_g_day <- if (!is.null(animal_dmi)) {
        if (dmi_unit == 'kg_day') animal_dmi * 1000 else animal_dmi
      } else {
        NA_real_
      }

      #4) resolve habitat_type: coerce to character for consistent grouping
      use_habitat <- 'habitat_type' %in% names(joined)
      if (use_habitat) {
        joined$habitat_type <- as.character(joined$habitat_type)
      }

      #5) build a stable biological-forage identifier for combined caps and detail
      # aggregation across SD groups
      joined$forage_id <- if (is.null(part_col)) {
        joined$plant_id
      } else {
        paste(joined$plant_id, joined[[part_col]], sep = '__')
      }

      #6) cap on each whole plant: the largest diet_proportion among its rows in
      # nutrition_data, so it does not depend on which parts or phenologies a
      # patch happens to list; blank or out-of-range rows left here are unused
      valid_cap <- !is.na(cap) & cap >= 0 & cap <= 1
      plant_cap <- tapply(
        X = cap[valid_cap],
        INDEX = as.character(nutrition_data$plant_id)[valid_cap],
        FUN = max
      )
      joined$plant_cap <- as.numeric(plant_cap[as.character(joined$plant_id)])

      #7) bio_df: one row per patch x forage at the biological level (pre-SD
      # expansion), used for total-biomass weighted mean DE/DP in summary and
      # habitat outputs; keep habitat_type if present
      bio_keep <- c('patch_id', 'forage_id', 'density_g_m2', 'de', 'dp',
                    if (use_habitat) 'habitat_type')
      bio_df <- joined[, bio_keep, drop = F]

      #8) expand into SD groups (or pass through unchanged)
      expanded <- expand_sd_groups(joined, use_variation)

      # ----------------------------------------------------------------------------------------------------------------------
      # output unit conversion factors
      # ----------------------------------------------------------------------------------------------------------------------

      #1) factor from internal g/m^2 to the chosen output area unit
      g_m2_to_out <- switch(
        output_area_unit,
        g_m2 = 1,
        kg_m2 = 1 / 1000,
        kg_ha = 10,
        g_ha = 10000,
        g_900m2 = 900
      )

      #2) factor from animal days per m^2 to days per output area; area only, since
      # g_m2_to_out also converts grams to kilograms
      m2_to_out <- switch(
        output_area_unit,
        g_m2 = 1,
        kg_m2 = 1,
        kg_ha = 10000,
        g_ha = 10000,
        g_900m2 = 900
      )

      #3) decimals kept in biomass columns; kg/m^2 values are small and need more
      bio_digits <- if (output_area_unit == 'kg_m2') 5 else 2

      #4) min_total_biomass is supplied in output_area_unit; convert to g/m^2
      min_total_g_m2 <- min_total_biomass / g_m2_to_out

      # ----------------------------------------------------------------------------------------------------------------------
      # iterate over patches x constraint pairs
      # ----------------------------------------------------------------------------------------------------------------------

      #1) enumerate patches and constraint pairs
      patches <- unique(expanded$patch_id)

      constraint_pairs <- data.frame(
        de_req = animal_de_req,
        dp_req = animal_dp_req,
        stringsAsFactors = F
      )

      #2) solve one LP per patch x constraint pair and collect summary/detail rows,
      # plus the unrounded solution for the habitat table
      summary_rows <- list()
      detail_rows <- list()
      used_rows <- list()

      for (pid in patches) {
        patch_df <- expanded[expanded$patch_id == pid, , drop = F]
        patch_bio_df <- bio_df[bio_df$patch_id == pid, , drop = F]
        for (k in seq_len(nrow(constraint_pairs))) {
          de_req_k <- constraint_pairs$de_req[k]
          dp_req_k <- constraint_pairs$dp_req[k]

          lp_res <- solve_one_lp(
            patch_df, de_req_k, dp_req_k, max_any_forage_prop
          )

          detail_rows[[length(detail_rows) + 1]] <- build_detail_row(
            patch_df, lp_res, de_req_k, dp_req_k, g_m2_to_out,
            bio_digits, part_col, use_habitat
          )
          summary_rows[[length(summary_rows) + 1]] <- build_summary_row(
            patch_bio_df, patch_df, lp_res, de_req_k, dp_req_k,
            g_m2_to_out, m2_to_out, bio_digits, dmi_g_day, min_total_g_m2, pid
          )
          if (use_habitat) {
            used_rows[[length(used_rows) + 1]] <- data.frame(
              patch_id = pid,
              pair = k,
              habitat_type = patch_df$habitat_type,
              de_adj = patch_df$de_adj,
              dp_adj = patch_df$dp_adj,
              used_g_m2 = lp_res$x,
              stringsAsFactors = F
            )
          }
        }
      }

      #3) stack rows, sort alphabetically by patch_id preserving constraint order
      summary_df <- do.call(what = rbind, args = summary_rows)
      detail_df <- do.call(what = rbind, args = detail_rows)

      summary_df <- summary_df[order(summary_df$patch_id), , drop = F]
      detail_df <- detail_df[order(detail_df$patch_id), , drop = F]
      rownames(summary_df) <- NULL
      rownames(detail_df) <- NULL

      #4) drop infeasible column if no patch x constraint pair was infeasible
      if (!any(summary_df$infeasible)) summary_df$infeasible <- NULL

      # ----------------------------------------------------------------------------------------------------------------------
      # build habitat table
      # ----------------------------------------------------------------------------------------------------------------------

      #1) summarize per habitat type only when habitat_type is present
      habitat_df <- if (use_habitat) {
        build_habitat_table(
          bio_df, detail_df, do.call(what = rbind, args = used_rows),
          constraint_pairs, g_m2_to_out, bio_digits
        )
      } else {
        NULL
      }

      # ----------------------------------------------------------------------------------------------------------------------
      # assemble fresh_output object
      # ----------------------------------------------------------------------------------------------------------------------

      #1) collect summary, detail, call, resolved inputs, and source data
      out <- list(
        summary = tibble::as_tibble(summary_df),
        detail = tibble::as_tibble(detail_df),
        call = call,
        inputs = list(
          biomass_unit = biomass_unit,
          de_unit = de_unit,
          dmi_unit = dmi_unit,
          output_area_unit = output_area_unit,
          area = area,
          animal_de_req = animal_de_req,
          animal_dp_req = animal_dp_req,
          animal_dmi = animal_dmi,
          max_any_forage_prop = max_any_forage_prop,
          min_total_biomass = min_total_biomass,
          use_variation = use_variation,
          use_habitat = use_habitat,
          part_col = part_col
        ),
        data = list(
          biomass_data = biomass_data,
          nutrition_data = nutrition_data
        )
      )

      #2) attach the habitat table when present and set the output class
      if (use_habitat) out$habitat <- tibble::as_tibble(habitat_df)

      class(out) <- c('fresh_output', 'list')
      out
    },
    warning = collect_warning
  )

  # ----------------------------------------------------------------------------------------------------------------------
  # attach warning log and return
  # ----------------------------------------------------------------------------------------------------------------------

  #1) record the collected warnings, or a sentinel string when none fired
  out$warnings <- if (length(warning_log) == 0) 'no warnings' else warning_log
  out

}


# ----------------------------------------------------------------------------------------------------------------------
# internal helpers
# ----------------------------------------------------------------------------------------------------------------------

#' Flag missing values: NA, or text that is empty or only spaces.
#'
#' @keywords internal
#' @noRd

is_blank <- function(x) {
  is.na(x) | !nzchar(trimws(as.character(x)))
}


#' Stop and list the problem rows: the first 20, then a count of the rest. R
#' cuts printed errors off at 1,000 characters by default, so that limit (and
#' the print width) is raised while the message prints, then restored.
#'
#' @keywords internal
#' @noRd

stop_rows <- function(msg,
                      rows
) {
  old <- options(warning.length = 8000, width = 200)
  on.exit(options(old))

  n <- nrow(rows)
  show <- as.data.frame(utils::head(x = rows, n = 20))
  msg <- paste0(
    msg, '\n',
    paste(utils::capture.output(print(show, row.names = F)), collapse = '\n')
  )
  if (n > 20) {
    msg <- paste0(msg, '\n(... ', n - 20, ' more rows, ', n, ' in total)')
  }
  stop(msg, call. = F)
}


#' Expand each forage into low/mid/high SD groups, using normal-distribution
#' probability mass: 0.1587 / 0.6827 / 0.1587. The mid group sits at the mean,
#' and the low/high groups at the average of their tails (about 1.53 SD from
#' the mean). Forages with NA SD values stay as a single (mid) group. Negative
#' adjusted de/dp values are clamped to 0 with a single combined warning.
#'
#' @keywords internal
#' @noRd

expand_sd_groups <- function(df,
                             use_variation
) {

  # ----------------------------------------------------------------------------------------------------------------------
  # pass through when variation is off
  # ----------------------------------------------------------------------------------------------------------------------

  #1) treat every forage as a single mid group with full density
  if (!use_variation) {
    df$group <- 'mid'
    df$group_prop <- 1
    df$de_adj <- df$de
    df$dp_adj <- df$dp
    df$density_group_g_m2 <- df$density_g_m2
    return(df)
  }

  # ----------------------------------------------------------------------------------------------------------------------
  # split single-group from multi-group forages
  # ----------------------------------------------------------------------------------------------------------------------

  #1) derive normal-distribution tail and mid probability mass
  p_tail <- stats::pnorm(q = -1)
  p_mid <- 1 - 2 * p_tail

  #2) average distance from the mean, in SDs, of values beyond 1 SD (about 1.53)
  k_tail <- stats::dnorm(x = 1) / p_tail

  #3) forages with both SDs present get expanded; others stay single
  has_sd <- !is.na(df$sd_de) & !is.na(df$sd_dp)
  single <- df[!has_sd, , drop = F]
  multi <- df[ has_sd, , drop = F]

  # ----------------------------------------------------------------------------------------------------------------------
  # build the group rows
  # ----------------------------------------------------------------------------------------------------------------------

  #1) single-SD forages become one mid group at full density
  if (nrow(single) > 0) {
    single$group <- 'mid'
    single$group_prop <- 1
    single$de_adj <- single$de
    single$dp_adj <- single$dp
    single$density_group_g_m2 <- single$density_g_m2
  }

  #2) multi-SD forages expand into low/mid/high groups, clamping negatives to 0
  if (nrow(multi) > 0) {
    low <- multi
    low$group <- 'low'
    low$group_prop <- p_tail
    low$de_adj <- pmax(low$de - k_tail * low$sd_de, 0)
    low$dp_adj <- pmax(low$dp - k_tail * low$sd_dp, 0)
    low$density_group_g_m2 <- low$density_g_m2 * p_tail

    mid <- multi
    mid$group <- 'mid'
    mid$group_prop <- p_mid
    mid$de_adj <- mid$de
    mid$dp_adj <- mid$dp
    mid$density_group_g_m2 <- mid$density_g_m2 * p_mid

    high <- multi
    high$group <- 'high'
    high$group_prop <- p_tail
    high$de_adj <- high$de + k_tail * high$sd_de
    high$dp_adj <- high$dp + k_tail * high$sd_dp
    high$density_group_g_m2 <- high$density_g_m2 * p_tail

    clamped <- (multi$de - k_tail * multi$sd_de < 0) |
      (multi$dp - k_tail * multi$sd_dp < 0)
    if (any(clamped, na.rm = T)) {
      warning(
        'Some low-group de/dp values were clamped to 0 because the mean minus ',
        'about 1.53 SD was negative.', call. = F
      )
    }
    multi <- rbind(low, mid, high)
  }
  rbind(single, multi)
}


#' Solve one LP for one patch and one constraint pair.
#' Returns a list with the solution vector, infeasibility flag, and the
#' identity of the binding constraint (de / dp / biomass).
#'
#' @keywords internal
#' @noRd

solve_one_lp <- function(df,
                         de_req,
                         dp_req,
                         max_any_forage_prop,
                         .tol = 1e-6) {

  # ----------------------------------------------------------------------------------------------------------------------
  # extract problem inputs
  # ----------------------------------------------------------------------------------------------------------------------

  #1) pull dimensions, bounds, nutrition vectors, and per-forage diet caps
  n <- nrow(df)
  b <- df$density_group_g_m2
  de <- df$de_adj
  dp <- df$dp_adj
  forages <- unique(df$forage_id)
  diet_lk <- tapply(X = df$diet_proportion, INDEX = df$forage_id, FUN = function(x) x[1])
  plant_id <- as.character(df$plant_id)
  plants <- unique(plant_id)
  plant_lk <- tapply(X = df$plant_cap, INDEX = plant_id, FUN = function(x) x[1])

  # ----------------------------------------------------------------------------------------------------------------------
  # build the objective and constraints
  # ----------------------------------------------------------------------------------------------------------------------

  #1) objective: maximize sum(x)
  objective <- rep(x = 1, times = n)

  #2) initialize the constraint matrix accumulators
  constr_rows <- list()
  constr_dir <- character()
  constr_rhs <- numeric()

  #3) availability: x_i <= b_i
  avail_mat <- diag(n)
  constr_rows <- c(constr_rows, split(x = avail_mat, f = seq_len(n)))
  constr_dir <- c(constr_dir, rep(x = '<=', times = n))
  constr_rhs <- c(constr_rhs, b)

  #4) DE concentration: sum((de_i - de_req) x_i) >= 0
  constr_rows <- c(constr_rows, list(de - de_req))
  constr_dir <- c(constr_dir, '>=')
  constr_rhs <- c(constr_rhs, 0)

  #5) DP concentration: sum((dp_i - dp_req) x_i) >= 0
  constr_rows <- c(constr_rows, list(dp - dp_req))
  constr_dir <- c(constr_dir, '>=')
  constr_rhs <- c(constr_rhs, 0)

  #6) per-forage diet_proportion caps (combined across SD groups)
  for (f in forages) {
    p_f <- diet_lk[[f]]
    if (p_f >= 1) next
    mask <- as.numeric(df$forage_id == f)
    constr_rows <- c(constr_rows, list(mask - p_f))
    constr_dir <- c(constr_dir, '<=')
    constr_rhs <- c(constr_rhs, 0)
  }

  #7) whole-plant caps (combined across parts or phenologies and SD groups); a
  # plant with one part or phenology in the patch is already held by #6
  for (p in plants) {
    if (plant_lk[[p]] >= 1) next
    if (length(unique(df$forage_id[plant_id == p])) == 1) next
    mask <- as.numeric(plant_id == p)
    constr_rows <- c(constr_rows, list(mask - plant_lk[[p]]))
    constr_dir <- c(constr_dir, '<=')
    constr_rhs <- c(constr_rhs, 0)
  }

  #8) generic max_any_forage_prop cap, also on the whole plant
  if (max_any_forage_prop < 1) {
    for (p in plants) {
      mask <- as.numeric(plant_id == p)
      constr_rows <- c(constr_rows, list(mask - max_any_forage_prop))
      constr_dir <- c(constr_dir, '<=')
      constr_rhs <- c(constr_rhs, 0)
    }
  }

  #9) assemble the matrix and solve
  constr_mat <- do.call(what = rbind, args = constr_rows)

  lp_out <- lpSolve::lp(
    direction = 'max',
    objective.in = objective,
    const.mat = constr_mat,
    const.dir = constr_dir,
    const.rhs = constr_rhs
  )

  infeasible <- lp_out$status != 0
  x <- if (infeasible) rep(x = NA_real_, times = n) else lp_out$solution

  # ----------------------------------------------------------------------------------------------------------------------
  # identify the binding constraint
  # ----------------------------------------------------------------------------------------------------------------------

  #1) determine which of DE, DP, total availability, or diet cap is at its limit
  limiting <- NA_character_

  if (!infeasible) {

    total_used <- sum(x)
    total_avail <- sum(b)

    if (total_used > 0) {
      mean_de_sol <- sum(de * x) / total_used
      mean_dp_sol <- sum(dp * x) / total_used
      at_de <- abs(mean_de_sol - de_req) < .tol * max(1, de_req)
      at_dp <- abs(mean_dp_sol - dp_req) < .tol * max(1, dp_req)
      at_biomass <- abs(total_used - total_avail) < .tol * max(1, total_avail)

      # check if any part or phenology is at its own cap, or any whole plant is
      # at its diet_proportion or max_any_forage_prop cap
      at_forage_cap <- any(vapply(X = forages, FUN = function(f) {
        prop_f <- sum(x[df$forage_id == f]) / total_used
        abs(prop_f - diet_lk[[f]]) < .tol
      }, FUN.VALUE = logical(1)))
      at_plant_cap <- any(vapply(X = plants, FUN = function(p) {
        prop_p <- sum(x[plant_id == p]) / total_used
        cap_p <- min(plant_lk[[p]], max_any_forage_prop)
        abs(prop_p - cap_p) < .tol
      }, FUN.VALUE = logical(1)))
      at_diet_cap <- at_forage_cap || at_plant_cap

      # priority: biomass > de > dp > diet_cap
      limiting <- if (at_biomass) {
        'biomass'
      } else if (at_de) {
        'de'
      } else if (at_dp) {
        'dp'
      } else if (at_diet_cap) {
        'diet_cap'
      } else {
        NA_character_
      }
    } else {
      limiting <- 'biomass'
    }
  }

  list(x = x, infeasible = infeasible, limiting = limiting)
}


#' Build the per-patch summary row.
#'
#' @keywords internal
#' @noRd

build_summary_row <- function(patch_bio_df,
                              patch_df,
                              lp_res,
                              de_req,
                              dp_req,
                              g_m2_to_out,
                              m2_to_out,
                              bio_digits,
                              dmi_g_day,
                              min_total_g_m2,
                              pid
) {

  # ----------------------------------------------------------------------------------------------------------------------
  # total-biomass weighted means
  # ----------------------------------------------------------------------------------------------------------------------

  #1) biological forage level, all forages in patch
  total_bio_g_m2 <- sum(patch_bio_df$density_g_m2)
  total_avail_out <- round(x = total_bio_g_m2 * g_m2_to_out, digits = bio_digits)

  if (total_bio_g_m2 > 0) {
    mean_de_total <- round(
      x = sum(patch_bio_df$de * patch_bio_df$density_g_m2) / total_bio_g_m2, digits = 2
    )
    mean_dp_total <- round(
      x = sum(patch_bio_df$dp * patch_bio_df$density_g_m2) / total_bio_g_m2, digits = 2
    )
  } else {
    mean_de_total <- NA_real_
    mean_dp_total <- NA_real_
  }

  # ----------------------------------------------------------------------------------------------------------------------
  # assemble the summary row
  # ----------------------------------------------------------------------------------------------------------------------

  #1) infeasible solve: NA the suitable-side columns
  if (lp_res$infeasible) {
    data.frame(
      patch_id = pid,
      de_req = de_req,
      dp_req = dp_req,
      total_biomass_available = total_avail_out,
      suitable_biomass = NA_real_,
      pct_suitable_biomass = NA_real_,
      animal_days_per_area = NA_real_,
      mean_de_total = mean_de_total,
      mean_dp_total = mean_dp_total,
      mean_de_suitable = NA_real_,
      mean_dp_suitable = NA_real_,
      n_forages_used = NA_integer_,
      limiting_constraint = NA_character_,
      infeasible = T,
      stringsAsFactors = F
    )
  } else {
    #2) feasible solve: compute suitable biomass, weighted means, and animal days
    suitable_g_m2 <- sum(lp_res$x)
    suitable_out <- round(x = suitable_g_m2 * g_m2_to_out, digits = bio_digits)
    pct_suitable <- round(
      x = if (total_bio_g_m2 > 0) suitable_g_m2 / total_bio_g_m2 * 100
      else NA_real_,
      digits = 2
    )
    if (suitable_g_m2 > 0) {
      mean_de_suitable <- round(
        x = sum(patch_df$de_adj * lp_res$x) / suitable_g_m2, digits = 2
      )
      mean_dp_suitable <- round(
        x = sum(patch_df$dp_adj * lp_res$x) / suitable_g_m2, digits = 2
      )
      used_per_forage <- tapply(X = lp_res$x, INDEX = patch_df$forage_id, FUN = sum)
      n_forages <- sum(used_per_forage > 1e-9)
    } else {
      mean_de_suitable <- NA_real_
      mean_dp_suitable <- NA_real_
      n_forages <- 0L
    }
    animal_days <- if (!is.na(dmi_g_day)) {
      adj_g_m2 <- max(suitable_g_m2 - min_total_g_m2, 0)
      (adj_g_m2 / dmi_g_day) * m2_to_out
    } else {
      NA_real_
    }
    data.frame(
      patch_id = pid,
      de_req = de_req,
      dp_req = dp_req,
      total_biomass_available = total_avail_out,
      suitable_biomass = suitable_out,
      pct_suitable_biomass = pct_suitable,
      animal_days_per_area = animal_days,
      mean_de_total = mean_de_total,
      mean_dp_total = mean_dp_total,
      mean_de_suitable = mean_de_suitable,
      mean_dp_suitable = mean_dp_suitable,
      n_forages_used = as.integer(n_forages),
      limiting_constraint = lp_res$limiting,
      infeasible = F,
      stringsAsFactors = F
    )
  }
}


#' Build per-forage detail rows for one patch x constraint pair, collapsing
#' SD groups back to the biological forage.
#'
#' @keywords internal
#' @noRd

build_detail_row <- function(patch_df,
                             lp_res,
                             de_req,
                             dp_req,
                             g_m2_to_out,
                             bio_digits,
                             part_col,
                             use_habitat
) {

  # ----------------------------------------------------------------------------------------------------------------------
  # aggregate sd groups back to biological forage
  # ----------------------------------------------------------------------------------------------------------------------

  #1) attach the solution and sum density/usage over the SD groups per forage
  patch_df$x_used <- lp_res$x

  agg_keys <- c('patch_id', 'plant_id',
                if (!is.null(part_col)) part_col,
                if (use_habitat) 'habitat_type',
                'forage_id')
  agg <- stats::aggregate(
    x = patch_df[, c('density_group_g_m2', 'x_used')],
    by = patch_df[, agg_keys, drop = F],
    FUN = function(v) if (all(is.na(v))) NA_real_ else sum(v, na.rm = T)
  )

  # ----------------------------------------------------------------------------------------------------------------------
  # compute output-unit columns
  # ----------------------------------------------------------------------------------------------------------------------

  #1) convert available and used biomass to output units
  agg$biomass_available <- round(x = agg$density_group_g_m2 * g_m2_to_out, digits = bio_digits)
  agg$biomass_used <- round(x = agg$x_used * g_m2_to_out, digits = bio_digits)

  total_used_g_m2 <- if (lp_res$infeasible) NA_real_ else sum(lp_res$x)

  #2) proportion of each forage's availability used, from unrounded values
  agg$prop_used <- round(x = ifelse(
    test = is.na(agg$x_used) | agg$density_group_g_m2 == 0,
    yes = NA_real_,
    no = agg$x_used / agg$density_group_g_m2
  ), digits = 2)

  #3) proportion of total diet drawn from each forage
  agg$prop_of_total <- round(
    x = if (lp_res$infeasible ||
            is.na(total_used_g_m2) ||
            total_used_g_m2 == 0) {
      rep(x = NA_real_, times = nrow(agg))
    } else {
      agg$x_used / total_used_g_m2
    },
    digits = 2
  )

  agg$de_req <- de_req
  agg$dp_req <- dp_req

  # ----------------------------------------------------------------------------------------------------------------------
  # drop helpers and order columns
  # ----------------------------------------------------------------------------------------------------------------------

  #1) drop internal helpers and reorder columns
  agg$density_group_g_m2 <- NULL
  agg$x_used <- NULL
  agg$forage_id <- NULL

  col_order <- c('patch_id', 'de_req', 'dp_req', 'plant_id',
                 if (!is.null(part_col)) part_col,
                 if (use_habitat) 'habitat_type',
                 'biomass_available', 'biomass_used',
                 'prop_used', 'prop_of_total')
  agg[, col_order, drop = F]
}


#' Build the habitat-type summary table.
#'
#' Averages per-patch values across patches for each habitat_type x
#' constraint pair. Patches where a habitat type is absent are excluded
#' from the patch-count denominator.
#'
#' @param bio_df Biological-forage-level data frame (pre-SD expansion) with
#'   columns patch_id, forage_id, density_g_m2, de, dp, habitat_type.
#' @param detail_df The assembled detail tibble (all patches, all constraint
#'   pairs) with columns patch_id, de_req, dp_req, habitat_type,
#'   biomass_available (in output units), biomass_used (in output units).
#' @param used_df The unrounded LP solutions, one row per forage x SD group
#'   per patch per constraint pair, with columns patch_id, pair (row of
#'   constraint_pairs), habitat_type, de_adj, dp_adj, used_g_m2.
#' @param constraint_pairs Data frame with de_req and dp_req columns.
#' @param g_m2_to_out Conversion factor from g/m^2 to output area unit.
#' @param bio_digits Decimals kept in the biomass columns.
#'
#' @keywords internal
#' @noRd

build_habitat_table <- function(bio_df,
                                detail_df,
                                used_df,
                                constraint_pairs,
                                g_m2_to_out,
                                bio_digits
) {

  # ----------------------------------------------------------------------------------------------------------------------
  # iterate over habitat types
  # ----------------------------------------------------------------------------------------------------------------------

  #1) enumerate habitat types and prepare the row accumulator
  habitat_types <- sort(unique(bio_df$habitat_type))
  rows <- list()

  for (ht in habitat_types) {
    bio_ht <- bio_df[bio_df$habitat_type == ht, , drop = F]

    # ----------------------------------------------------------------------------------------------------------------------
    # per-patch totals for this habitat type
    # ----------------------------------------------------------------------------------------------------------------------

    #1) patches that contain this habitat type
    patches_ht <- unique(bio_ht$patch_id)
    n_patches <- length(patches_ht)

    #2) per-patch total biomass density and weighted mean DE/DP (total)
    total_bio_per_patch <- vapply(X = patches_ht, FUN = function(pid) {
      d <- bio_ht[bio_ht$patch_id == pid, , drop = F]
      sum(d$density_g_m2) * g_m2_to_out
    }, FUN.VALUE = numeric(1))

    wt_de_total_per_patch <- vapply(X = patches_ht, FUN = function(pid) {
      d <- bio_ht[bio_ht$patch_id == pid, , drop = F]
      w <- sum(d$density_g_m2)
      if (w > 0) sum(d$de * d$density_g_m2) / w else NA_real_
    }, FUN.VALUE = numeric(1))

    wt_dp_total_per_patch <- vapply(X = patches_ht, FUN = function(pid) {
      d <- bio_ht[bio_ht$patch_id == pid, , drop = F]
      w <- sum(d$density_g_m2)
      if (w > 0) sum(d$dp * d$density_g_m2) / w else NA_real_
    }, FUN.VALUE = numeric(1))

    mean_total_bio <- round(x = mean(total_bio_per_patch), digits = bio_digits)
    mean_de_total <- round(x = mean(x = wt_de_total_per_patch, na.rm = T), digits = 2)
    mean_dp_total <- round(x = mean(x = wt_dp_total_per_patch, na.rm = T), digits = 2)

    # ----------------------------------------------------------------------------------------------------------------------
    # per-constraint suitable summaries
    # ----------------------------------------------------------------------------------------------------------------------

    for (k in seq_len(nrow(constraint_pairs))) {
      de_req_k <- constraint_pairs$de_req[k]
      dp_req_k <- constraint_pairs$dp_req[k]

      #1) pull suitable biomass per patch from detail_df for this ht x constraint
      det_k <- detail_df[
        detail_df$de_req == de_req_k &
          detail_df$dp_req == dp_req_k &
          detail_df$habitat_type == ht &
          detail_df$patch_id %in% patches_ht, , drop = F
      ]

      #2) per-patch suitable biomass; biomass_used in detail is already in output
      # units, weighted directly as it is proportional to g/m^2
      suit_per_patch <- vapply(X = patches_ht, FUN = function(pid) {
        d <- det_k[det_k$patch_id == pid, , drop = F]
        sum(d$biomass_used, na.rm = T)
      }, FUN.VALUE = numeric(1))

      #3) weighted mean DE/DP suitable: SD-adjusted values weighted by the biomass
      # the LP selected, from the unrounded solution as in the patch summary; NA
      # where nothing was selected (same 1e-9 cutoff as n_forages_used)
      used_k <- used_df[
        used_df$pair == k &
          used_df$habitat_type %in% ht, , drop = F
      ]

      wt_de_suit_per_patch <- vapply(X = patches_ht, FUN = function(pid) {
        d <- used_k[used_k$patch_id == pid, , drop = F]
        w <- sum(d$used_g_m2)
        if (!is.na(w) && w > 1e-9) sum(d$de_adj * d$used_g_m2) / w else NA_real_
      }, FUN.VALUE = numeric(1))

      wt_dp_suit_per_patch <- vapply(X = patches_ht, FUN = function(pid) {
        d <- used_k[used_k$patch_id == pid, , drop = F]
        w <- sum(d$used_g_m2)
        if (!is.na(w) && w > 1e-9) sum(d$dp_adj * d$used_g_m2) / w else NA_real_
      }, FUN.VALUE = numeric(1))

      mean_suit_bio <- round(x = mean(x = suit_per_patch, na.rm = T), digits = bio_digits)
      mean_de_suitable <- round(x = mean(x = wt_de_suit_per_patch, na.rm = T), digits = 2)
      mean_dp_suitable <- round(x = mean(x = wt_dp_suit_per_patch, na.rm = T), digits = 2)

      #4) emit one row per habitat type x constraint pair
      rows[[length(rows) + 1]] <- data.frame(
        habitat_type = ht,
        de_req = de_req_k,
        dp_req = dp_req_k,
        mean_total_biomass_per_area = mean_total_bio,
        mean_suitable_biomass_per_area = mean_suit_bio,
        mean_de_total = mean_de_total,
        mean_dp_total = mean_dp_total,
        mean_de_suitable = mean_de_suitable,
        mean_dp_suitable = mean_dp_suitable,
        stringsAsFactors = F
      )
    }
  }

  # ----------------------------------------------------------------------------------------------------------------------
  # stack the result
  # ----------------------------------------------------------------------------------------------------------------------

  #1) bind rows and clear row names
  result <- do.call(what = rbind, args = rows)
  rownames(result) <- NULL
  result
}
