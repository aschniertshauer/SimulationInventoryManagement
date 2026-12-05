#' Forecasting Demand
#'
#' Fits three forecasting models (ETS, Naive and Croston) to classified demand
#' data and returns the in-sample (one-step-ahead) fitted values. Pure base R,
#' all parts are processed together in a single vectorised pass.
#'
#' @param df_classified A data frame containing classified demand data with
#'   columns `Part`, `Control_Period` and `Demand`.
#' @param ets_alpha Numeric. Smoothing parameter (alpha) of the level of the
#'   ETS(A,N,N) model / simple exponential smoothing. Default is 0.2.
#' @param croston_demand_param Numeric. Smoothing parameter for demand size
#'   in the Croston model. Default is 0.2.
#' @param croston_interval_param Numeric. Smoothing parameter for the
#'   inter-arrival interval in the Croston model. Default is 0.2.
#' @param croston_type Character. Variant of Croston's method: "croston",
#'   "sba" (Syntetos-Boylan approximation) or "sbj" (Shale-Boylan-Johnston).
#'   Default is "sbj".
#'
#' @return A tibble with exactly one row per `Part` and `Control_Period`
#'   (sorted by both) and the columns `Part`, `Control_Period`, `Demand`,
#'   `ets_fitted`, `ets_resid`, `naive_fitted`, `naive_resid`,
#'   `croston_fitted` and `croston_resid`. Residual = `Demand` - fitted.
#'
#' @details
#' No parameters are estimated. All models are initialised with the demand of
#' the first period of each part, so the first period has no fitted value
#' (`NA`) and the second period's fitted value equals the first demand:
#'
#' \describe{
#'   \item{Naive}{fitted_t = Demand_{t-1}.}
#'   \item{ETS}{Level l_1 = Demand_1,
#'     l_t = alpha * Demand_t + (1 - alpha) * l_{t-1}; fitted_t = l_{t-1}.}
#'   \item{Croston}{Demand size z and interval p are initialised with
#'     z = Demand_1 and p = 1 (period 1 counts as a demand occurrence).
#'     They are updated only in periods with non-zero demand:
#'     z = a_d * Demand_t + (1 - a_d) * z,
#'     p = a_i * q + (1 - a_i) * p, where q is the number of periods since
#'     the previous occurrence. fitted_{t+1} = coeff * z / p with
#'     coeff = 1 ("croston"), 1 - a_i / 2 ("sba") or
#'     1 - a_i / (2 - a_i) ("sbj"). With "sba"/"sbj" the second period's
#'     fitted value is therefore coeff * Demand_1.}
#' }
#'
#' @examples
#' \dontrun{
#' df_classified <- data.frame(
#'   Part = rep(c("A", "B"), each = 12),
#'   Control_Period = rep(1:12, 2),
#'   Demand = c(0, 5, 0, 0, 3, 0, 2, 0, 0, 4, 0, 1,
#'              10, 12, 8, 15, 11, 9, 14, 10, 13, 11, 12, 10)
#' )
#'
#' results <- forecasting_demand(df_classified)
#'
#' results_custom <- forecasting_demand(
#'   df_classified,
#'   ets_alpha = 0.3,
#'   croston_type = "sba"
#' )
#' }
#'
#' @importFrom stats filter
#' @importFrom tibble as_tibble
#'
#' @export
forecasting_demand <- function(
  df_classified,
  ets_alpha = 0.2,
  croston_demand_param = 0.2,
  croston_interval_param = 0.2,
  croston_type = "sbj"
) {
  # Validate inputs ----------------------------------------------------------

  if (!is.data.frame(df_classified)) {
    stop("df_classified must be a data frame")
  }

  required_cols <- c("Part", "Control_Period", "Demand")
  missing_cols <- setdiff(required_cols, names(df_classified))
  if (length(missing_cols) > 0) {
    stop(paste(
      "Missing required columns:",
      paste(missing_cols, collapse = ", ")
    ))
  }

  check_param <- function(x, name) {
    if (!is.numeric(x) || length(x) != 1L || is.na(x) || x <= 0 || x >= 1) {
      stop(name, " must be a numeric value between 0 and 1 (exclusive)")
    }
  }
  check_param(ets_alpha, "ets_alpha")
  check_param(croston_demand_param, "croston_demand_param")
  check_param(croston_interval_param, "croston_interval_param")

  valid_croston_types <- c("croston", "sba", "sbj")
  if (
    !is.character(croston_type) ||
      length(croston_type) != 1L ||
      !croston_type %in% valid_croston_types
  ) {
    stop(paste(
      "croston_type must be one of:",
      paste(valid_croston_types, collapse = ", ")
    ))
  }

  # Sort by Part / Control_Period and build group structure ----------------

  part <- df_classified[["Part"]]
  period <- df_classified[["Control_Period"]]
  y <- as.numeric(df_classified[["Demand"]])
  lines <- as.numeric(df_classified[["Lines"]])
  idi <- as.numeric(df_classified[["IDI"]])
  cv2 <- as.numeric(df_classified[["CV2"]])
  class_sbc <- df_classified[["Class_SBC"]]
  class_sbc_dominant <- df_classified[["Class_SBC_Dominant"]]

  if (anyNA(y)) {
    stop("Demand must not contain missing values")
  }
  if (anyNA(part) || anyNA(period)) {
    stop("Part and Control_Period must not contain missing values")
  }

  ord <- order(part, period, method = "radix")
  part <- part[ord]
  period <- period[ord]
  y <- y[ord]
  n <- length(y)

  new_grp <- c(TRUE, part[-1L] != part[-n])[seq_len(n)]
  if (n > 1L && any(!new_grp & c(FALSE, period[-1L] == period[-n]))) {
    stop("Duplicate Control_Period values within a Part")
  }

  grp <- cumsum(new_grp) # group id per row
  starts <- which(new_grp) # first row of each group
  lens <- diff(c(starts, n + 1L))
  pos <- seq_len(n) - rep.int(starts, lens) + 1L # position within group

  # Exponential smoothing x_j = a * u_j + (1 - a) * x_{j-1}, restarted in
  # every group with x_0 = u at the group's first element (so x_1 = u_1).
  # One C-level pass (stats::filter) over all groups; the carry-over from
  # the previous group is removed and the start value added afterwards.
  grouped_ses <- function(u, a, first, grp_id, k) {
    b <- 1 - a
    f <- as.numeric(stats::filter(a * u, b, method = "recursive"))
    carry <- c(0, f)[first][grp_id] # value just before group
    x <- f + b^k * (u[first][grp_id] - carry)
    x[first] <- u[first] # exact start value
    x
  }

  # Value of the previous row within the same group (NA in the first row)
  shift1 <- function(v) {
    out <- c(NA_real_, v[-n])
    out[starts] <- NA_real_
    out
  }

  # Naive --------------------------------------------------------------------

  fit_naive <- shift1(y)

  # ETS(A,N,N) / simple exponential smoothing, level starts at Demand_1 -----

  fit_ets <- shift1(grouped_ses(y, ets_alpha, starts, grp, pos))

  # Croston ------------------------------------------------------------------

  a_i <- croston_interval_param
  coeff <- switch(
    croston_type,
    croston = 1,
    sba = 1 - a_i / 2,
    sbj = 1 - a_i / (2 - a_i)
  )

  # Occurrences: first period of each part plus every non-zero demand
  ev <- which(new_grp | y != 0)
  ev_new <- new_grp[ev]
  ev_first <- which(ev_new)
  ev_k <- seq_along(ev) -
    rep.int(ev_first, diff(c(ev_first, length(ev) + 1L))) +
    1L

  ev_int <- c(1L, diff(pos[ev])) # periods since last occurrence
  ev_int[ev_first] <- 1L # initial interval p = 1

  z <- grouped_ses(y[ev], croston_demand_param, ev_first, cumsum(ev_new), ev_k)
  p <- grouped_ses(as.numeric(ev_int), a_i, ev_first, cumsum(ev_new), ev_k)
  ratio <- coeff * z / p

  # Each period gets the ratio of the most recent occurrence before it
  last_ev <- cumsum(new_grp | y != 0)
  fit_croston <- shift1(ratio[last_ev])

  # Assemble output: one row per Part / Control_Period ---------------------

  out <- data.frame(
    Part = part,
    Control_Period = period,
    Demand = y,
    Lines = lines,
    Ets_Fitted = fit_ets,
    Ets_Resid = y - fit_ets,
    Naive_Fitted = fit_naive,
    Naive_Resid = y - fit_naive,
    Croston_Fitted = fit_croston,
    Croston_Resid = y - fit_croston,
    IDI = idi,
    CV2 = cv2,
    Class_SBC = class_sbc,
    Class_SBC_Dominant = class_sbc_dominant,
    stringsAsFactors = FALSE
  )
  tibble::as_tibble(out)
}
