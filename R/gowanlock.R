#' @title Gowanlock-inspired catalog habitability (experimental)
#' @description Screens supplied planetary catalogs for potential complex-life
#' habitability after spatially localized sterilizing events.
#' @param planets Data frame with numeric x, y, z, formation_time and logical eligible.
#' @param events Data frame with numeric x, y, z, time and radius; may be empty.
#' @param now Nonnegative scalar evaluation time.
#' @param evolution_time Nonnegative scalar required uninterrupted evolutionary time.
#' @details Each planet's evolutionary clock starts at formation and resets at
#' the latest event within its radius occurring from formation through now.
#' Eligible planets pass if their uninterrupted interval meets the threshold.
#' Use consistent spatial units and a common time origin and unit.
#' @section Historical Background:
#' Gowanlock, Patton and McConnell (2011) modeled Galactic habitability by
#' combining stellar and planetary populations with supernova sterilization.
#' This function isolates the event-screening component using supplied catalogs.
#' @section Assumptions:
#' Positions are fixed; events have spherical, deterministic reset zones.
#' Eligibility is supplied externally. A reset restarts the evolutionary clock.
#' @section Limitations:
#' This adaptation does not reproduce Galactic population synthesis, metallicity
#' evolution, supernova luminosity distributions or orbital motion. The threshold
#' is a scenario parameter, not a universal biological timescale. Classification
#' does not establish the existence of life.
#' @section Computational Details:
#' The package validator checks finite numeric inputs and relevant bounds.
#' Event order is immaterial because the latest applicable time is retained.
#' Complexity is proportional to the product of the two catalog sizes.
#' @return A list with planets (including last_reset, uninterrupted_time and
#' habitable), n_habitable (count), and fraction (relative to all input planets).
#' @examples
#' planets <- data.frame(x = c(0, 10), y = 0, z = 0,
#'                       formation_time = 0, eligible = TRUE)
#' events <- data.frame(x = 0, y = 0, z = 0, time = 8, radius = 1)
#' gowanlock(planets, events, now = 10, evolution_time = 4)
#' @references
#' Gowanlock, M. G., Patton, D. R., and McConnell, S. M. (2011).
#' A model of habitability within the Milky Way galaxy.
#' \emph{Astrobiology}, 11(9), 855-873. \doi{10.1089/ast.2010.0555}
#' @export
gowanlock <- function(planets, events, now, evolution_time) {
  pc <- c("x", "y", "z", "formation_time", "eligible")
  ec <- c("x", "y", "z", "time", "radius")
  if (!is.data.frame(planets) || !all(pc %in% names(planets)) ||
      nrow(planets) == 0L || !is.data.frame(events) ||
      !all(ec %in% names(events))) stop("Invalid catalogs", call. = FALSE)
  .et_num(now, "now", scalar = TRUE)
  .et_num(evolution_time, "evolution_time", scalar = TRUE)
  for (nm in c("x", "y", "z")) {
    .et_num(planets[[nm]], nm, lower = -Inf)
    if (nrow(events)) .et_num(events[[nm]], nm, lower = -Inf)
  }
  .et_num(planets$formation_time, "formation_time", upper = now)
  if (!is.logical(planets$eligible) || anyNA(planets$eligible))
    stop("eligible must be logical", call. = FALSE)
  if (nrow(events)) {
    .et_num(events$time, "event time")
    .et_num(events$radius, "radius")
  }
  last <- planets$formation_time
  for (i in seq_len(nrow(events))) {
    if (events$time[i] > now) next
    distance <- sqrt((planets$x - events$x[i])^2 +
                       (planets$y - events$y[i])^2 +
                       (planets$z - events$z[i])^2)
    hit <- distance <= events$radius[i] & events$time[i] >= planets$formation_time
    last[hit] <- pmax(last[hit], events$time[i])
  }
  planets$last_reset <- last
  planets$uninterrupted_time <- now - last
  planets$habitable <- planets$eligible & planets$uninterrupted_time >= evolution_time
  list(planets = planets, n_habitable = sum(planets$habitable),
       fraction = mean(planets$habitable))
}
