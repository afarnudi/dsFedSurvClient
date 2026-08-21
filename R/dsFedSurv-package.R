#' dsFedSurvClient: DataSHIELD Client-Side Functions for Federated Survival Analysis
#'
#' @description
#' Client-side companion to the server-side package `dsFedSurv`. Together
#' they implement **ODACH-CC** (One-shot Distributed Algorithm for Cox
#' models, Case-Cohort variant; Luo et al. 2021,
#' \doi{10.1101/2021.04.18.21255694}) on top of the DataSHIELD/Opal
#' infrastructure: fitting a Cox proportional-hazards model across several
#' sites' individual participant data (IPD) **without any individual-level
#' record ever leaving its site**. This package holds the analyst-facing
#' entry point, [ds.design()], which drives the multi-round exchange with
#' each site's `dsFedSurv` installation via `DSI::datashield.aggregate()`;
#' only per-site model summaries (coefficients, derivatives, variances)
#' ever cross the network, and every server-side round is additionally
#' gated by that node's own disclosure-control settings.
#'
#' @section Usage:
#' Call [ds.design()] with the name of the assigned data frame on every
#' site, the site names (its first element identifying the lead site), and
#' a `control` list describing the outcome, candidate risk factors, and
#' case-cohort weighting scheme. See [ds.design()] for the full three-round
#' protocol and the exact `control` fields required.
#'
#' @seealso [ds.design()]
#' @keywords internal
"_PACKAGE"
