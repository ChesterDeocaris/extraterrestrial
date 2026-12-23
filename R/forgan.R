#' @title Forgan-inspired planetary Monte Carlo testbed (experimental)
#'
#' @description Simulates sequential biological and technological transitions
#' for a fixed catalog of planets, followed by a terminal destruction event.
#' This simplified adaptation does not reproduce the original Galactic model.
#'
#' @param p_life Probability of abiogenesis for each planet.
#' @param p_intelligence Conditional probability of intelligence given life.
#' @param p_communication Conditional probability of communication given intelligence.
#' @param p_destroy Conditional probability of destruction given communication.
#' @param nsim Number of independent simulations, an integer from 1 to 100000.
#'
#' @details
#' Probability arguments may be scalars or vectors of a common length.
#' For planet i, the probability of survival through all stages is
#' \code{p_life[i] * p_intelligence[i] * p_communication[i] * (1 - p_destroy[i])},
#' after scalar recycling. Summation over planets gives the expected surviving
#' count. Each realization produces counts at the four successive stages.
#'
#' @section Historical Background:
#' Forgan (2009) developed a numerical Monte Carlo framework for comparing
#' hypotheses concerning extraterrestrial life and intelligence. The present
#' function adopts the simulation-based approach but replaces the synthetic
#' Galactic population with a user-defined set of planetary probabilities.
#'
#' @section Assumptions:
#' The planetary catalog and transition probabilities remain constant between
#' realizations. Stage probabilities are conditional on success at the previous
#' stage. Outcomes for different planets and realizations are independent.
#' Destruction is a binary terminal outcome rather than a temporal hazard.
#'
#' @section Limitations:
#' Galactic population synthesis, biological reset mechanisms and panspermia
#' are excluded. The model does not account for planetary ages, spatial
#' relationships, civilization interactions or communicative lifetimes.
#' Surviving counts do not directly measure present-day detectability.
#' Simulated variation is conditional on fixed inputs and does not propagate
#' uncertainty in the probability parameters.
#'
#' @section Computational Details:
#' Shared package validators enforce finite probabilities between zero and one,
#' compatible vector lengths and an integer simulation count within the allowed
#' range. Four sets of uniform random variates generate nested Bernoulli outcomes
#' in each realization. The result stores four counts per realization; analytic
#' means are sums of conditional probability products. Runtime scales with the
#' product of catalog size and simulation count. The function advances the R
#' random-number generator state. Use \code{set.seed()} for reproducibility.
#'
#' @return A list with \code{simulations}, a data frame of simulated counts,
#' and \code{expected}, a named numeric vector of analytic expected counts.
#' Both use the stage names life, intelligence, communication and surviving.
#'
#' @examples
#' set.seed(123)
#' forgan(rep(0.1, 100), 0.2, 0.5, 0.1, nsim = 10)
#'
#' @references
#' Forgan, D. (2009). A numerical testbed for hypotheses of extraterrestrial
#' life and intelligence. International Journal of Astrobiology.
#' \doi{10.1017/S1473550408004321}.
#'
#' @export
forgan <- function(p_life,p_intelligence,p_communication,p_destroy,nsim=100L) {
  d <- .et_args(list(p_life=p_life,p_intelligence=p_intelligence,
                     p_communication=p_communication,p_destroy=p_destroy),
                c("p_life","p_intelligence","p_communication","p_destroy"))
  .et_num(nsim,"nsim",positive=TRUE,scalar=TRUE,integer=TRUE,upper=100000)
  m <- nrow(d)
  sim <- t(vapply(seq_len(nsim),function(i) {
    life <- stats::runif(m)<d$p_life
    intelligence <- life & stats::runif(m)<d$p_intelligence
    communication <- intelligence & stats::runif(m)<d$p_communication
    surviving <- communication & stats::runif(m)>=d$p_destroy
    c(life=sum(life),intelligence=sum(intelligence),communication=sum(communication),
      surviving=sum(surviving))
  },numeric(4)))
  colnames(sim) <- c("life","intelligence","communication","surviving")
  list(simulations=as.data.frame(sim),expected=c(life=sum(d$p_life),
                                                 intelligence=with(d,sum(p_life*p_intelligence)),
                                                 communication=with(d,sum(p_life*p_intelligence*p_communication)),
                                                 surviving=with(d,sum(p_life*p_intelligence*p_communication*(1-p_destroy)))))
}
