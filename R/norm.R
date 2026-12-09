#' Generic Normalization Procedure
#'
#' This is a generic normalization procedure with which
#' you can create your own normalization method.
#'
#' @param .data A data frame containing vowel formant data
#' @param ... [`<tidy-select>`][dplyr::dplyr_tidy_select] One or more unquoted
#' expressions separated by commas. These should target the vowel formant
#' data columns.
#' @param .by  [`<tidy-select>`][dplyr::dplyr_tidy_select] A selection of
#' columns to group by. Typically a column of speaker IDs.
#' @param .by_formant Whether or not the normalization method is formant
#' intrinsic.
#' @param .by_token Whether or not the normalization method is vowel intrinsic
#' @param .agg_by [`<tidy-select>`][dplyr::dplyr_tidy_select] A selection of
#' columns to to pre-aggregate by. Typically a column of vowel category labels.
#' @param .agg_fun A function to use to pre-aggregate values.
#' @param .exclude A logical column, or expression that evaulates to a logical vector
#' identifying rows to exclude from the normalization parameter estimates.
#' Any rows with `TRUE` are excluded.
#' @param .L An expression defining the location parameter.
#' See Details for more information.
#' @param .S An expression defining the scale parameter.
#' See Details for more information.
#' @param .pre_trans A function to apply to formant values before normalization.
#' @param .post_trans A function to apply to formant values after normalization.
#' @param .drop_orig Whether or not to drop the original formant data columns.
#' @param .keep_params Whether or not to keep the Location (`*_.L`) and Scale
#' (`*_.S`) normalization parameters
#' @param .names A [glue::glue()] expression for naming the normalized
#' data columns. The `"{.formant}"` portion corresponds to the name of the original
#' formant columns.
#' @param .call Used for internal purposes.
#'
#' @eval options::as_params(".silent" = "tidynorm.silent")
#' @importFrom rlang  env_name
#'
#' @details
#' The following `norm_*` procedures are built on top of `norm_generic()`.
#'
#' - [norm_lobanov]
#' - [norm_nearey]
#' - [norm_deltaF]
#' - [norm_wattfab]
#' - [norm_barkz]
#'
#' ### Location and Scale expressions
#' All normalization procedures built on [norm_generic] produce normalized
#' formant values (\eqn{\hat{F}}) by subtracting a location parameter
#' (\eqn{L}) and dividing by a scale parameter (\eqn{S}).
#'
#' \deqn{
#' \hat{F} = \frac{F-L}{S}
#' }
#'
#' The expressions for calculating \eqn{L} and \eqn{S} can be
#' passed to `.L` and `.S`, respectively. Available values for
#' these expressions are
#'
#' \describe{
#'  \item{`.formant`}{The original formant value}
#'  \item{`.formant_num`}{The number of the formant. (e.g. 1 for F1, 2 for F2 etc)}
#' }
#'
#' Along with any data columns from your original data.
#'
#' ### Pre and Post normalization transforms
#' To apply any transformations before or after normalization,
#' you can pass a function to `.pre_trans` and `.post_trans`.
#'
#' ### Formant In/Extrinsic Normalization
#' If `.by_formant` is `TRUE`, normalization will be formant intrinsic.
#' If `.by_formant` is `FALSE`, normalization will be formant extrinsic.
#'
#' ### Token In/Extrinsic Normalization
#' If `.by_token` is `TRUE`, normalization will be token intrinsic.
#' If `.by_token` is `FALSE`, normalization will be token extrinsic.
#'
#' ### Pre-aggregation
#' To address imbalanced data across vowel classes, you can pre-aggregate
#' formant values by passing vowel class column(s) to `.agg_by`, and
#' and an aggregating function to `.agg_fun`. The aggregation will be done
#' after any `.pre_trans` transformation is applied, and will be done
#' either formant intrinsically or formant extrinsically based on the
#' setting passed to `.by_formant`.
#'
#' @returns
#' A data frame of normalized formant values
#'
#' @example inst/examples/ex-norm_generic.R
#' @importFrom options opt
#'
#' @export
norm_generic <- function(
  .data,
  ...,
  .by = NULL,
  .by_formant = FALSE,
  .by_token = FALSE,
  .agg_by = NULL,
  .agg_fun = \(x) mean(x, na.rm = T),
  .L = 0,
  .S = 1,
  .pre_trans = identity,
  .post_trans = identity,
  .exclude = NULL,
  .drop_orig = FALSE,
  .keep_params = FALSE,
  .names = "{.formant}_n",
  .silent = opt("tidynorm.silent"),
  .call = caller_env()
) {
  if (env_name(.call) == "global") {
    .call <- rlang::current_env()
  }

  args <- names(call_match())
  fmls <- names(fn_fmls())
  check_args(args, fmls, .call)

  targets <- expr(c(...))
  cols <- enquos(
    .by = .by
  )

  .names2 <- glue::glue(.names, .formant = ".formant")

  prev_attr <- attributes(.data)$norminfo

  check_by_grouping(.data, {{ .by }}, call = .call)
  check_any_grouping(.data, {{ .by }}, call = .call)

  # grouping <- rlang::enquo(.by)
  group_pos <- tidyselect::eval_select(
    enquo(.by),
    data = .data
  )

  target_pos <- try_fetch(
    tidyselect::eval_select(targets, data = .data),
    error = \(cnd) selection_errors(cnd, arg = "...", call = .call)
  )

  agg_pos <- try_fetch(
    tidyselect::eval_select(enquo(.agg_by), data = .data),
    error = \(cnd) selection_errors(cnd, arg = "...", call = .call)
  )

  # adding an id col for safety in
  # pivoting
  .data <- dplyr::mutate(
    .data,
    .id = dplyr::row_number()
  ) |>
    dplyr::relocate(
      !!sym(".id"),
      .before = 1
    )

  # all normalization happens
  # longwise
  .data <- tidyr::pivot_longer(
    .data,
    any_of(names(target_pos)),
    names_to = ".formant_name",
    values_to = ".formant_orig"
  ) |>
    dplyr::mutate(
      .formant_num = name_to_formant_num(!!sym(".formant_name")),
      .formant = .pre_trans(!!sym(".formant_orig"))
    ) |>
    arrange(
      !!sym(".formant_num")
    )

  # see if the data is grouped
  grouped_by <- dplyr::group_vars(
    .data
  )

  # augment grouping as necessary to
  # match .by_formant
  norm_grouping <- expr({{ .by }})
  agg_grouping <- expr({{ .agg_by }})
  exclusion <- expr({{ .exclude }})
  if (quo_is_null(exclusion)) {
    exclusion <- expr(FALSE)
  }

  if (.by_formant & length(grouped_by > 0)) {
    .data <- dplyr::group_by(
      .data,
      !!sym(".formant_name"),
      .add = TRUE
    )
  } else if (.by_formant) {
    norm_grouping <- expr(c(!!norm_grouping, !!sym(".formant_name")))
  }

  if (.by_token & length(grouped_by > 0)) {
    .data <- dplyr::group_by(
      .data,
      !!sym(".id"),
      .add = TRUE
    )
  } else if (.by_token) {
    norm_grouping <- expr(c(!!norm_grouping, !!sym(".id")))
  }

  if (!rlang::quo_is_null(agg_grouping)) {
    if (length(grouped_by > 0)) {
      norm_params <- .data |>
        dplyr::filter(
          !(!!exclusion)
        ) |>
        tidyr::unite(".agg", {{ .agg_by }}) |>
        group_by(
          !!sym(".agg"),
          .add = TRUE
        ) |>
        summarise(
          .formant = .agg_fun(!!sym(".formant"))
        ) |>
        summarise(
          .L = {{ .L }},
          .S = {{ .S }}
        )
    } else {
      norm_params <- .data |>
        filter(
          !(!!exclusion)
        ) |>
        dplyr::summarise(
          .by = c(!!norm_grouping, !!agg_grouping,!!sym(".formant_num")),
          .formant = .agg_fun(!!sym(".formant")),
        ) |>
        dplyr::summarise(
          .by = c(!!norm_grouping),
          .L = {{ .L }},
          .S = {{ .S }},
        )
    }
  } else {
    if (length(grouped_by > 0)) {
      norm_params <- .data |>
        dplyr::filter(
          !(!!exclusion)
        ) |>
        dplyr::summarise(
          .L = {{ .L }},
          .S = {{ .S }}
        )
    } else {
      norm_params <- .data |>
        dplyr::filter(!(!!exclusion)) |>
        dplyr::summarise(
          .by = !!norm_grouping,
          .L = {{ .L }},
          .S = {{ .S }}
        )
    }
  }

  param_joining <- c(
    dplyr::group_vars(.data),
    names(
      tidyselect::eval_select(norm_grouping, norm_params)
    )
  )

  if (length(param_joining) == 0) {
    .data <- dplyr::cross_join(
      .data,
      norm_params
    )
  } else {
    .data <- left_join(
      .data,
      norm_params,
      by = param_joining
    )
  }

  .data <- .data |>
    mutate(
      "{.names2}" := .post_trans((!!sym(".formant") - .L) / .S)
    ) |>
    mutate(
      .formant = !!sym(".formant_orig")
    )

  # set up value columns for pivoting
  # back wide
  if (!.keep_params) {
    .data <- dplyr::select(
      .data,
      -c(!!sym(".L"), !!sym(".S"))
    )
  }
  .data <- dplyr::select(
    .data,
    -!!sym(".formant_num"),
    -!!sym(".formant_orig")
  )

  # pivot_back wide
  .data <- tidyr::pivot_wider(
    .data,
    names_from = !!sym(".formant_name"),
    values_from = c(
      tidyselect::starts_with(".formant") &
        !tidyselect::all_of(".formant_name"),
      tidyselect::any_of(c(".L", ".S"))
    ),
    names_glue = "{.formant_name}_{.value}"
  )

  # move normalized columns adjacent to
  # original
  .data <- .data |>
    dplyr::select(-any_of(".id")) |>
    dplyr::relocate(
      c(
        tidyselect::matches("_.formant"),
        tidyselect::ends_with("_.L"),
        tidyselect::ends_with("_.S")
      ),
      .before = min(target_pos)
    )

  # remove _.col from names
  .data <- dplyr::rename_with(
    .data,
    .cols = tidyselect::matches("_.formant"),
    .fn = \(x) stringr::str_remove(x, "_.formant")
  )

  # if .drop_orig
  if (.drop_orig) {
    .data <- dplyr::select(
      .data,
      -(!!targets)
    )
  }

  norm_info <- list(
    .op = "normalized",
    .targets = names(target_pos),
    .norm_cols = glue::glue(.names, .formant = names(target_pos)),
    .by = names(group_pos),
    .by_formant = .by_formant,
    .norm_procedure = "tidynorm::norm_generic",
    .pre_trans = as.character(substitute(.pre_trans)),
    .post_trans = as.character(substitute(.post_trans))
  )

  if (.by_token) {
    norm_info <- c(
      norm_info,
      list(.by_token = .by_token)
    )
  }

  if (!quo_is_null(agg_grouping)) {
    norm_info <- c(
      norm_info,
      list(
        .agg_by = names(agg_pos)
      )
    )
  }

  if (!quo_is_null(enquo(.exclude))) {
    norm_info <- c(
      norm_info,
      .exclude = as_label(substitute(exclusion))
    )
  }

  norm_info <- c(
    norm_info,
    .norm = glue::glue(
      "(.formant - {quo_name(enquo(.L))})/({quo_name(enquo(.S))})"
    )
  )

  attr(.data, "norminfo") <- prev_attr
  attr(.data, "normalized") <- TRUE
  .data <- append_norm_info(
    .data,
    norm_info
  )

  wrap_up(.data, .silent)

  return(.data)
}

#' Lobanov Normalize
#' @inheritParams norm_generic
#'
#' @param .by_formant Ignored by this procedure
#' @eval options::as_params(".silent" = "tidynorm.silent")
#'
#' @details
#'
#' \deqn{
#'   \hat{F}_{ij} = \frac{F_{ij} - L_i}{S_i}
#' }
#'
#' \deqn{
#'   L_i = \frac{1}{N}\sum_{j=1}^{N}F_{ij}
#' }
#'
#' \deqn{
#'   S_i = \sqrt{\frac{\sum(F_{ij}-L_i)^2}{N-1}}
#' }
#'
#' Where
#' - \eqn{\hat{F}} is the normalized formant
#' - \eqn{i} is the formant number
#' - \eqn{j} is the token number
#'
#' ### Pre-aggregation
#' To address imbalanced data across vowel classes
#' (Lobanov 2.0 (Brand et al., 2021)), you can pre-aggregate
#' formant values by passing vowel class column(s) to `.agg_by`, and
#' and an aggregating function to `.agg_fun`. The aggregation will be done
#' after any `.pre_trans` transformation is applied, and will be done
#' either formant intrinsically or formant extrinsically based on the
#' setting passed to `.by_formant`.
#'
#' @returns
#' A data frame of Lobanov normalized formant values.
#'
#' @references
#' Lobanov, B. (1971). Classification of Russian vowels spoken by different listeners.
#' Journal of the Acoustical Society of America, 49, 606–608.
#'
#' Brand, J., Hay, J., Clark, L., Watson, K., & Sóskuthy, M. (2021).
#' Systematic co-variation of monophthongs across speakers of New Zealand
#' English. Journal of Phonetics, 88, 101096.
#' \doi{10.1016/j.wocn.2021.101096}
#'
#' @example inst/examples/ex-norm_lobanov.R
#' @importFrom options opt
#' @export
norm_lobanov <- function(
  .data,
  ...,
  .by = NULL,
  .by_formant = TRUE,
  .agg_by = NULL,
  .agg_fun = \(x) mean(x, na.rm = T),
  .exclude = NULL,
  .drop_orig = FALSE,
  .keep_params = FALSE,
  .names = "{.formant}_z",
  .silent = opt("tidynorm.silent")
) {
  args <- names(call_match())
  fmls <- names(fn_fmls())
  check_args(args, fmls)

  targets <- rlang::expr(c(...))

  .data <- norm_generic(
    .data,
    !!targets,
    .by = {{ .by }},
    .agg_by = {{ .agg_by }},
    .agg_fun = .agg_fun,
    .pre_trans = identity,
    .post_trans = identity,
    .exclude = {{ .exclude }},
    .L = mean(!!sym(".formant"), na.rm = T),
    .S = sd(!!sym(".formant"), na.rm = T),
    .by_formant = TRUE,
    .drop_orig = .drop_orig,
    .keep_params = .keep_params,
    .names = .names,
    .silent = TRUE
  )

  .data <- update_norm_info(
    .data,
    list(.norm_procedure = "tidynorm::norm_lobanov")
  )

  wrap_up(.data, .silent)

  return(.data)
}

#' Nearey Normalize
#' @inheritParams norm_generic
#' @eval options::as_params(".silent" = "tidynorm.silent")
#' @importFrom options opt
#' @importFrom rlang `!!`
#'
#' @details
#' When formant extrinsic:
#' \deqn{
#'  \hat{F}_{ij} = \log(F_{ij}) - L
#' }
#' \deqn{
#'  L = \frac{1}{MN}\sum_{i=1}^M\sum_{j=1}^N \log(F_{ij})
#' }
#'
#' When formant intrinsic:
#' \deqn{
#'  \hat{F}_{ij} = \log(F_{ij}) - L_{i}
#' }
#'
#' \deqn{
#'   L_i = \frac{1}{N}\sum_{j=1}^{N}\log(F_{ij})
#' }
#'
#' Where
#' - \eqn{\hat{F}} is the normalized formant
#' - \eqn{i} is the formant number
#' - \eqn{j} is the token number
#'
#' ### Pre-aggregation
#' To address imbalanced data across vowel classes, you can pre-aggregate
#' formant values by passing vowel class column(s) to `.agg_by`, and
#' and an aggregating function to `.agg_fun`. The aggregation will be done
#' after any `.pre_trans` transformation is applied, and will be done
#' either formant intrinsically or formant extrinsically based on the
#' setting passed to `.by_formant`.
#'
#' @returns
#' A data frame of Nearey normalized formant values.
#'
#' @example inst/examples/ex-norm_nearey.R
#'
#' @references
#' Nearey, T. M. (1978). Phonetic Feature Systems for Vowels \[Ph.D.\].
#' University of Alberta.
#' @export
norm_nearey <- function(
  .data,
  ...,
  .by = NULL,
  .by_formant = FALSE,
  .agg_by = NULL,
  .agg_fun = \(x) mean(x, na.rm = T),
  .exclude = NULL,
  .drop_orig = FALSE,
  .keep_params = FALSE,
  .names = "{.formant}_lm",
  .silent = opt("tidynorm.silent")
) {
  args <- names(call_match())
  fmls <- names(fn_fmls())
  check_args(args, fmls)

  targets <- rlang::expr(c(...))

  .data <- norm_generic(
    .data,
    !!targets,
    .by = {{ .by }},
    .agg_by = {{ .agg_by }},
    .agg_fun = .agg_fun,
    .pre_trans = log,
    .post_trans = identity,
    .exclude = {{ .exclude }},
    .L = mean(!!sym(".formant"), na.rm = T),
    .S = 1,
    .by_formant = .by_formant,
    .drop_orig = .drop_orig,
    .keep_params = .keep_params,
    .names = .names,
    .silent = TRUE
  )

  .data <- update_norm_info(
    .data,
    list(.norm_procedure = "tidynorm::norm_nearey")
  )

  wrap_up(.data, .silent)

  return(.data)
}

#' Delta F Normalize
#' @inheritParams norm_generic
#'
#' @param .by_formant Ignored by this procedure
#' @eval options::as_params(".silent" = "tidynorm.silent")
#' @importFrom options opt
#'
#' @details
#' \deqn{
#'  \hat{F}_{ij} = \frac{F_{ij}}{S}
#' }
#' \deqn{
#'  S = \frac{1}{MN}\sum_{i=1}^M\sum_{j=1}^N \frac{F_{ij}}{i-0.5}
#' }
#'
#' Where
#' - \eqn{\hat{F}} is the normalized formant
#' - \eqn{i} is the formant number
#' - \eqn{j} is the token number
#'
#' ### Pre-aggregation
#' To address imbalanced data across vowel classes, you can pre-aggregate
#' formant values by passing vowel class column(s) to `.agg_by`, and
#' and an aggregating function to `.agg_fun`. The aggregation will be done
#' after any `.pre_trans` transformation is applied, and will be done
#' either formant intrinsically or formant extrinsically based on the
#' setting passed to `.by_formant`.
#'
#' @references
#' Johnson, K. (2020). The \eqn{\Delta}F method of vocal tract length normalization for vowels.
#' Laboratory Phonology: Journal of the Association for Laboratory Phonology, 11(1),
#' Article 1. \doi{10.5334/labphon.196}
#'
#' @returns
#' A data frame of Delta F normalized formant values.
#'
#' @example inst/examples/ex-norm_deltaF.R
#'
#' @export
norm_deltaF <- function(
  .data,
  ...,
  .by = NULL,
  .agg_fun = \(x) mean(x, na.rm = T),
  .by_formant = FALSE,
  .agg_by = NULL,
  .exclude = NULL,
  .drop_orig = FALSE,
  .keep_params = FALSE,
  .names = "{.formant}_df",
  .silent = opt("tidynorm.silent")
) {
  args <- names(call_match())
  fmls <- names(fn_fmls())
  check_args(args, fmls)

  targets <- rlang::expr(c(...))

  .data <- norm_generic(
    .data,
    !!targets,
    .by = {{ .by }},
    .agg_by = {{ .agg_by }},
    .agg_fun = .agg_fun,
    .pre_trans = identity,
    .post_trans = identity,
    .exclude = {{ .exclude }},
    .L = 0,
    .S = mean(!!sym(".formant") / (!!sym(".formant_num") - 0.5), na.rm = T),
    .by_formant = FALSE,
    .drop_orig = .drop_orig,
    .keep_params = .keep_params,
    .names = .names,
    .silent = TRUE
  )

  .data <- update_norm_info(
    .data,
    list(.norm_procedure = "tidynorm::norm_deltaF")
  )

  wrap_up(.data, .silent)

  return(.data)
}

#' Watt & Fabricius Normalize
#' @inheritParams norm_generic
#' @param .by_formant Ignored by this procedure
#' @eval options::as_params(".silent" = "tidynorm.silent")
#' @importFrom options opt
#'
#' @details
#' This is a modified version of the Watt & Fabricius Method. The original
#' method identified point vowels over which F1 and F2 centroids were calculated.
#' The procedure here just identifies centroids by taking the mean of
#' all formant values.
#'
#' \deqn{
#' \hat{F}_{ij} = \frac{F_{ij}}{S_i}
#' }
#'
#' \deqn{
#'  S_i = \frac{1}{N}\sum_{j=1}^N F_{ij}
#' }
#'
#' Where
#' - \eqn{\hat{F}} is the normalized formant
#' - \eqn{i} is the formant number
#' - \eqn{j} is the token number
#'
#' ### Pre-aggregation
#' To address imbalanced data across vowel classes, you can pre-aggregate
#' formant values by passing vowel class column(s) to `.agg_by`, and
#' and an aggregating function to `.agg_fun`. The aggregation will be done
#' after any `.pre_trans` transformation is applied, and will be done
#' either formant intrinsically or formant extrinsically based on the
#' setting passed to `.by_formant`.
#'
#' @returns
#' A data fame of Watt & Fabricius normalized formant values.
#'
#' @references
#' Watt, D., & Fabricius, A. (2002). Evaluation of a technique for improving the
#' mapping of multiple speakers’ vowel spaces in the F1 ~ F2 plane.
#' Leeds Working Papers in Linguistics and Phonetics, 9, 159–173.
#'
#' @example inst/examples/ex-norm_wattfab.R
#'
#' @export
norm_wattfab <- function(
  .data,
  ...,
  .by = NULL,
  .by_formant = TRUE,
  .agg_by = NULL,
  .agg_fun = \(x) mean(x, na.rm = T),
  .drop_orig = FALSE,
  .keep_params = FALSE,
  .names = "{.formant}_wf",
  .silent = opt("tidynorm.silent")
) {
  args <- names(call_match())
  fmls <- names(fn_fmls())
  check_args(args, fmls)

  targets <- rlang::expr(c(...))

  .data <- norm_generic(
    .data,
    !!targets,
    .by = {{ .by }},
    .agg_by = {{ .agg_by }},
    .agg_fun = .agg_fun,
    .pre_trans = identity,
    .post_trans = identity,
    .L = 0,
    .S = mean(!!sym(".formant"), na.rm = T),
    .by_formant = TRUE,
    .drop_orig = .drop_orig,
    .keep_params = .keep_params,
    .names = .names,
    .silent = TRUE
  )

  .data <- update_norm_info(
    .data,
    list(.norm_procedure = "tidynorm::norm_wattfab")
  )

  wrap_up(.data, .silent)

  return(.data)
}

#' Bark Difference Normalize
#'
#' @inheritParams norm_generic
#' @eval options::as_params(".silent" = "tidynorm.silent")
#' @importFrom options opt
#'
#' @details
#' This is a within-token normalization technique. First all formants are
#' converted to Bark (see [hz_to_bark]), then, within each token, F3 is
#' subtracted from F1 and F2.
#'
#' \deqn{
#' \hat{F}_{ij} = F_{ij} - L_j
#' }
#'
#' \deqn{
#' L_j = F_{3j}
#' }
#'
#' ### Pre-aggregation
#' As a vowel-intrinsic normalization technique, the Bark differenc methid
#' is incompatible with pre-aggregation.
#'
#' @returns
#' A data frame of Bark Difference normalized formant values
#'
#' @references
#' Syrdal, A. K., & Gopal, H. S. (1986). A perceptual model of vowel
#' recognition based on the auditory representation of American English vowels.
#' The Journal of the Acoustical Society of America, 79(4), 1086–1100.
#' \doi{10.1121/1.393381}
#' @example inst/examples/ex-norm_barkz.R
#' @export
norm_barkz <- function(
  .data,
  ...,
  .by = NULL,
  .drop_orig = FALSE,
  .keep_params = FALSE,
  .names = "{.formant}_bz",
  .silent = opt("tidynorm.silent")
) {
  args <- names(call_match())
  fmls <- names(fn_fmls())
  check_args(args, fmls)

  targets <- rlang::expr(c(...))
  target_pos <- tidyselect::eval_select(targets, .data)
  formant_nums <- name_to_formant_num(names(target_pos))

  if (length(target_pos) < 3) {
    cli_abort(
      message = c(
        "{.fn tidynorm::norm_barkz} requires F3."
      )
    )
  }

  f3 <- names(target_pos)[formant_nums == 3]

  .data <- norm_generic(
    .data,
    !!targets,
    .by = {{ .by }},
    .pre_trans = hz_to_bark,
    .post_trans = identity,
    .L = (!!sym(".formant"))[3],
    .S = 1,
    .by_formant = FALSE,
    .by_token = TRUE,
    .drop_orig = .drop_orig,
    .keep_params = .keep_params,
    .names = .names,
    .silent = TRUE
  )

  .data <- update_norm_info(
    .data,
    list(
      .norm_procedure = "tidynorm::norm_barkz",
      .f3 = f3
    )
  )

  wrap_up(.data, .silent)

  return(.data)
}
