#' Zufallsstichprobe von Teilen mit Kontrollperioden erzeugen
#'
#' Zieht eine Zufallsstichprobe von Teilen aus einem täglichen Bedarfsdatensatz,
#' beschränkt jede Teilenummer auf die ersten `n_days` Tage (chronologisch) und
#' ergänzt Zeitindizes für die Simulation des Bestandsmanagements:
#' laufender Tag, Tag innerhalb der Kontrollperiode, Kontrollperiode
#' (Zeitpunkt für Bestellung und Prognose) und Kontrolljahr (Vergleich der
#' Ergebnisse).
#'
#' @param data Ein Data Frame bzw. Tibble mit täglichen Bedarfen. Muss
#'   mindestens die Spalten `Part` (character), `Date` (Date) und optional
#'   `Month` enthalten; weitere Spalten (z. B. `Demand`, `Lines`) werden
#'   übernommen.
#' @param n_parts Anzahl der zufällig zu ziehenden Teile. Standard alle, d.h. keine Stichprobe: `11422`.
#' @param n_days Anzahl der Tage, die je Teil behalten werden (ab dem
#'   frühesten Datum). Standard: `960`.
#' @param period_length Länge einer Kontrollperiode in Tagen. Standard: `20`.
#' @param year_length Länge eines Kontrolljahres in Tagen. Standard: `240`
#'   (= 12 Kontrollperioden à 20 Tage).
#' @param complete_only Logisch. Wenn `TRUE` (Standard), werden nur Teile
#'   gezogen, die mindestens `n_days` Beobachtungen haben. So hat jedes Teil
#'   in der Stichprobe exakt `n_days` Zeilen.
#' @param seed Optionaler Integer für [set.seed()], um die Stichprobe
#'   reproduzierbar zu machen. Standard: `NULL` (kein Seed).
#' @param drop_dates Logisch. Wenn `TRUE` (Standard), werden die Spalten
#'   `Date` und `Month` entfernt.
#'
#' @return Ein Tibble mit den ursprünglichen Spalten (ohne `Date`/`Month`,
#'   falls `drop_dates = TRUE`) sowie:
#'   \describe{
#'     \item{Day}{Laufender Tag je Teil, `1` bis `n_days`.}
#'     \item{Control_Day}{Tag innerhalb der Kontrollperiode,
#'       `1` bis `period_length`.}
#'     \item{Control_Period}{Nummer der Kontrollperiode; am Ende jeder
#'       Periode wird bestellt bzw. prognostiziert.}
#'     \item{Control_Year}{Nummer des Kontrolljahres; dient dem Vergleich
#'       der Ergebnisse des Bestandsmanagements.}
#'   }
#'
#' @examples
#' \dontrun{
#' sample_df_daily <- sample_parts_daily(parts_daily, n_parts = 1000, seed = 42)
#'
#' # Kleinere Stichprobe, ein Jahr mit 12 Perioden à 20 Tagen
#' sample_parts_daily(parts_daily, n_parts = 50, n_days = 240)
#' }
#'
#' @importFrom dplyr distinct slice_sample semi_join group_by arrange
#'   slice_head mutate ungroup select filter count row_number any_of
#' @importFrom rlang .data abort
#' @export
sample_parts_daily <- function(
  data,
  n_parts = 11422,
  n_days = 960,
  period_length = 20,
  year_length = 240,
  complete_only = TRUE,
  seed = NULL,
  drop_dates = TRUE
) {
  # --- Eingaben prüfen -------------------------------------------------------
  required_cols <- c("Part", "Date")
  missing_cols <- setdiff(required_cols, names(data))
  if (length(missing_cols) > 0) {
    rlang::abort(paste0(
      "Fehlende Spalte(n) in `data`: ",
      paste(missing_cols, collapse = ", ")
    ))
  }
  if (year_length %% period_length != 0) {
    rlang::abort("`year_length` muss ein Vielfaches von `period_length` sein.")
  }

  data <- dplyr::ungroup(data)

  # --- Kandidaten bestimmen --------------------------------------------------
  # Optional nur Teile mit ausreichend langer Historie zulassen
  candidates <- if (complete_only) {
    data |>
      dplyr::count(.data$Part) |>
      dplyr::filter(.data$n >= n_days) |>
      dplyr::select("Part")
  } else {
    dplyr::distinct(data, .data$Part)
  }

  if (nrow(candidates) < n_parts) {
    rlang::abort(paste0(
      "Nur ",
      nrow(candidates),
      " geeignete Teile vorhanden, angefordert: ",
      n_parts,
      "."
    ))
  }

  # --- Zufallsstichprobe ziehen ----------------------------------------------
  if (!is.null(seed)) {
    set.seed(seed)
  }
  sampled_parts <- dplyr::slice_sample(candidates, n = n_parts)

  # --- Daten filtern und Zeitindizes ergänzen --------------------------------
  result <- data |>
    # semi_join filtert nur, statt Spalten zu duplizieren
    dplyr::semi_join(sampled_parts, by = "Part") |>
    dplyr::arrange(.data$Part, .data$Date) |>
    dplyr::group_by(.data$Part) |>
    # Nur die ersten n_days Tage je Teil
    dplyr::slice_head(n = n_days) |>
    dplyr::mutate(
      # Laufender Tag 1 ... n_days
      Day = dplyr::row_number(),
      # Tag innerhalb der Kontrollperiode 1 ... period_length
      Control_Day = (.data$Day - 1L) %% period_length + 1L,
      # Kontrollperiode: Bestellung/Prognose am Periodenende
      Control_Period = (.data$Day - 1L) %/% period_length + 1L,
      # Kontrolljahr: Vergleich der Bestandsmanagement-Ergebnisse
      Control_Year = (.data$Day - 1L) %/% year_length + 1L
    ) |>
    dplyr::ungroup()

  if (drop_dates) {
    result <- dplyr::select(result, -dplyr::any_of(c("Date", "Month")))
  }

  result
}
