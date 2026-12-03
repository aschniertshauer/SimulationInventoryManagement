#' Classify Spare Part Demand Patterns on Rolling Basis
#'
#' Classifies spare parts based on their demand patterns using the SBC
#' (Syntetos-Boylan-Croston) classification scheme. The function analyzes
#' monthly aggregated demand data using a rolling window of past periods
#' and adds classification and metric columns to the input dataframe.
#'
#' @param df A tibble/data.frame containing monthly aggregated demand data.
#'   Must include the following columns:
#'   \describe{
#'     \item{Part}{Character. Unique part identifier.}
#'     \item{Control_Period}{Integer. Period identifier for ordering.}
#'     \item{Demand}{Numeric. Aggregated demand per control period.}
#'   }
#' @param window_size Integer. Number of past periods to include in the
#'   rolling window (default: 12). The classification at period n is based
#'   on periods n-1, n-2, ..., n-window_size.
#'
#' @return The input dataframe with four additional columns:
#'   \describe{
#'     \item{Class_SBC}{Character. Demand classification based on rolling window
#'       of past periods, one of:
#'       \itemize{
#'         \item NA: Insufficient history (window not complete)
#'         \item "Non-Moving": No demand in any period within window
#'         \item "One-Timer": Demand occurred in only one period within window
#'         \item "Smooth": Regular demand with low variability (CV² < 0.5, IDI < 1.33)
#'         \item "Intermittent": Sporadic demand with low variability (CV² < 0.5, IDI >= 1.33)
#'         \item "Erratic": Regular demand with high variability (CV² >= 0.5, IDI < 1.33)
#'         \item "Lumpy": Sporadic demand with high variability (CV² >= 0.5, IDI >= 1.33)
#'       }
#'     }
#'     \item{CV2}{Numeric. Squared coefficient of variation of non-zero demand
#'       within the rolling window of past periods. Measures demand size
#'       variability. NA if fewer than 2 positive periods or window incomplete.}
#'     \item{IDI}{Numeric. Inter-Demand Interval within the rolling window of
#'       past periods, calculated as the average number of periods between
#'       demands (per Syntetos & Boylan, 2005). NA if no positive demand periods
#'       or window incomplete.}
#'     \item{Class_SBC_Dominant}{Character. The most frequently occurring
#'       classification for each part across all periods. NA values in Class_SBC
#'       are excluded when determining the dominant class. In case of ties,
#'       the first occurring class is selected. Returns NA if all Class_SBC
#'       values are NA for a part.}
#'   }
#'
#' @details
#' The function implements the SBC classification scheme proposed by Syntetos
#' and Boylan (2005) on a rolling basis using only past data. For each period n,
#' it uses the demand history from periods n-1, n-2, ..., n-window_size
#' (excluding the current period) to calculate the classification metrics:
#' \itemize{
#'   \item CV² (squared coefficient of variation): \code{(sd(x) / mean(x))^2}
#'     calculated on non-zero demand values only
#'   \item IDI (Inter-Demand Interval): \code{periods / n_positive_periods},
#'     representing the average number of periods between demands
#' }
#'
#' This approach ensures that the classification at time n is based solely on
#' information available before time n, making it suitable for forecasting
#' applications.
#'
#' The classification thresholds are CV² = 0.5 and IDI = 1.33, as recommended
#' in the original paper.
#'
#' This function is designed to work with monthly aggregated data from
#' \code{\link{aggregate_monthly}}.
#'
#' @references
#' Syntetos, A. A., & Boylan, J. E. (2005). The accuracy of intermittent demand
#' estimates. International Journal of Forecasting, 21(2), 303-314.
#'
#' @seealso \code{\link{aggregate_monthly}} for preparing monthly data.
#'
#' @examples
#' \dontrun{
#' # Prepare monthly data
#' df_monthly <- aggregate_monthly(df_daily)
#'
#' # Classify all parts with default 12-period window
#' # Classification at period n uses periods n-1, n-2, ..., n-12
#' df_classified <- classify_parts_rolling(df_monthly)
#'
#' # Classify with custom window size (e.g., 24 periods)
#' df_classified <- classify_parts_rolling(df_monthly, window_size = 24)
#'
#' # View dominant classification per part
#' df_classified %>%
#'   distinct(Part, Class_SBC_Dominant) %>%
#'   count(Class_SBC_Dominant)
#' }
#'
#' @import data.table
#' @importFrom tibble as_tibble
#' @importFrom dplyr group_by mutate ungroup left_join distinct
#' @export
classify_parts_rolling <- function(df, window_size = 12) {
  # Convert to data.table (make copy to avoid modifying original)
  dt <- as.data.table(copy(df))
  setorder(dt, Part, Control_Period)

  window <- window_size

  # Rolling sums for metrics calculation (using current + past)
  dt[,
    `:=`(
      roll_n_temp = frollsum(
        as.numeric(Demand > 0),
        n = window,
        align = "right"
      ),
      roll_sum_temp = frollsum(
        fifelse(Demand > 0, Demand, 0),
        n = window,
        align = "right"
      ),
      roll_sum_sq_temp = frollsum(
        fifelse(Demand > 0, Demand^2, 0),
        n = window,
        align = "right"
      )
    ),
    by = Part
  ]

  # Shift by 1 to use only past periods (n-1, n-2, ..., n-window_size)
  dt[,
    `:=`(
      roll_n = shift(roll_n_temp, n = 1L, type = "lag"),
      roll_sum = shift(roll_sum_temp, n = 1L, type = "lag"),
      roll_sum_sq = shift(roll_sum_sq_temp, n = 1L, type = "lag")
    ),
    by = Part
  ]

  # Remove temporary columns
  dt[, c("roll_n_temp", "roll_sum_temp", "roll_sum_sq_temp") := NULL]

  # Calculate IDI: periods / number of positive demands
  dt[, IDI := fifelse(roll_n > 0, window / roll_n, NA_real_)]

  # Calculate CV2: (sd / mean)^2 with Bessel's correction
  dt[,
    CV2 := {
      mean_nz <- roll_sum / roll_n
      var_nz <- (roll_sum_sq / roll_n - mean_nz^2) * roll_n / (roll_n - 1L)
      fifelse(roll_n > 1L, var_nz / (mean_nz^2), NA_real_)
    }
  ]

  # Classification
  dt[,
    Class_SBC := fcase(
      is.na(roll_n)           , NA_character_  ,
      roll_n == 0L            , "Non-Moving"   ,
      roll_n == 1L            , "One-Timer"    ,
      CV2 < 0.5 & IDI < 1.33  , "Smooth"       ,
      CV2 < 0.5 & IDI >= 1.33 , "Intermittent" ,
      CV2 >= 0.5 & IDI < 1.33 , "Erratic"      ,
      default = "Lumpy"
    )
  ]

  # Clean up helper columns
  dt[, c("roll_n", "roll_sum", "roll_sum_sq") := NULL]

  # Convert back to tibble
  setDF(dt)
  result <- as_tibble(dt)

  # Calculate dominant class per part (excluding NAs)
  dominant_class <- result %>%
    filter(!is.na(Class_SBC)) %>%
    group_by(Part, Class_SBC) %>%
    summarise(n = n(), .groups = "drop") %>%
    group_by(Part) %>%
    slice_max(n, n = 1, with_ties = FALSE) %>%
    ungroup() %>%
    select(Part, Class_SBC_Dominant = Class_SBC)

  # Join back to result
  result <- result %>%
    left_join(dominant_class, by = "Part")

  return(result)
}
