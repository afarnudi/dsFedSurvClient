#' @title Fit a federated Cox model across DataSHIELD sites (ODACH-CC)
#' @description Client-side orchestrator for the ODACH-CC (One-shot
#'   Distributed Algorithm for Cox models, Case-Cohort variant) protocol.
#'   `ds.design()` drives three rounds of communication with the
#'   server-side counterparts `design.initiateDS()`, `design.deriveDS()`,
#'   and `design.estimateDS()` (package `dsFedSurv`), fitting a Cox
#'   proportional-hazards model across every site's individual participant
#'   data **without ever pooling or transmitting individual-level
#'   records** — only per-site model summaries (coefficients, derivatives,
#'   variances) cross the network, each round decoded server-side only
#'   after that node's own disclosure-control gate passes.
#' @param x a character string naming the data frame to analyse — the
#'   symbol previously assigned on every site via `DSI::datashield.assign()`
#'   (not the data itself). Passed through unchanged to every round; each
#'   server-side function resolves it locally with
#'   `eval(parse(text = x))`.
#' @param site_names a character vector of site names as they appear in
#'   `names(datasources)`. **Only the first element, `site_names[1]`, is
#'   used** — it identifies the *lead* site, the only one that runs round 3
#'   (`design.estimateDS()`) since that is the only round requiring the
#'   already-pooled cross-site derivatives. Any further elements are
#'   currently ignored; all sites in `datasources` still take part in
#'   rounds 1 and 2 regardless of what `site_names` contains.
#' @param control a list of analysis settings, threaded through and
#'   progressively enriched across all three rounds. The caller must
#'   supply at least:
#'   \describe{
#'     \item{outcome}{character, the survival formula's left-hand side,
#'       e.g. `"Surv(time, status)"` for a single event time, or
#'       `"Surv(time_in, time_out, status)"` for interval (start/stop)
#'       data.}
#'     \item{variables}{character vector, the candidate risk factor names.}
#'     \item{sites}{character vector naming every participating site, in
#'       **the same order as `datasources`**. Used only to size and index
#'       the array that accumulates each site's round-2 derivatives
#'       (`K <- length(control$sites)`, then `derivatives[[i]]` is assumed
#'       to be site `control$sites[i]`'s contribution) — `ds.design()`
#'       does not itself verify that `length(control$sites) ==
#'       length(datasources)` or that the ordering actually matches, so
#'       getting this wrong silently attributes one site's derivatives to
#'       another.}
#'     \item{strata_names}{optional character vector of stratification
#'       variable names; omit or set `NULL` for no stratification.}
#'     \item{method}{optional, `"Cohort"` or `"Prentice"` (case-cohort
#'       weighting scheme). Defaults to `"Cohort"` if omitted —
#'       `ds.design()` fills this in automatically when `control$method`
#'       is `NULL`.}
#'     \item{optim_method, optim_maxit}{passed straight through to
#'       `stats::optim()` for the lead site's round-3 surrogate
#'       optimisation. Not defaulted by `ds.design()`; must be supplied or
#'       `optim()` will error server-side.}
#'   }
#'   `ds.design()` itself adds `beta_init` (after round 1), then
#'   `logL_all_D1`, `logL_all_D2`, `S_i_sum`, and `N` (after round 2) — the
#'   caller does not need to (and should not) set these.
#' @param datasources optional list of `DSConnection` objects, as returned
#'   by `DSI::datashield.login()`. Defaults to
#'   `DSI::datashield.connections_find()` when `NULL`. Every connection in
#'   this list participates in rounds 1 and 2; only the one whose name
#'   matches `site_names[1]` participates in round 3.
#' @return The list returned by `design.estimateDS()` on the lead site:
#'   \describe{
#'     \item{bbar}{numeric vector, the federated initial estimate
#'       (`control$beta_init`) the final optimisation started from.}
#'     \item{btilde}{numeric vector, the final federated Cox coefficient
#'       estimate.}
#'     \item{setilde}{numeric vector, robust (sandwich) standard errors
#'       for `btilde`.}
#'     \item{Htilde}{numeric matrix, the Hessian of the surrogate
#'       log-likelihood at `btilde`.}
#'     \item{site, site_size}{the lead site's identifier and row count.}
#'   }
#' @details Each round re-serialises `control` to a hex string (`deparse()`
#'   the list, then hex-encode the resulting text byte by byte) before
#'   sending it, matching the decode performed server-side by each
#'   `design.*DS()` function.
#'
#'   \strong{Round 1 (initialize).} `design.initiateDS()` is called on
#'   every site in `datasources`; each returns a local Cox fit
#'   (`bhat_i`, `Vhat_i`). These are combined into a federated initial
#'   estimate via inverse-variance-weighted meta-analysis:
#'   \deqn{\hat\beta_{meta,j} = \frac{\sum_i \hat b_{i,j} / \hat v_{i,j}}{\sum_i 1 / \hat v_{i,j}}}
#'   stored as `control$beta_init` for round 2.
#'
#'   \strong{Round 2 (derive).} `design.deriveDS()` is called on every site
#'   at `beta_init`; each returns its local log partial likelihood's score
#'   (`logL_D1`), Hessian (`logL_D2`), and sandwich "meat" matrix (`S_i`).
#'   These are summed across all `K <- length(control$sites)` sites into
#'   `control$logL_all_D1`, `control$logL_all_D2`, and `control$S_i_sum`,
#'   alongside the total pooled sample size `control$N`.
#'
#'   \strong{Round 3 (estimate).} `design.estimateDS()` is called on the
#'   lead site only, with the fully enriched `control`. It builds a
#'   second-order Taylor surrogate for the pooled log partial likelihood
#'   from the cross-site sums and maximises it locally — the one-shot
#'   federated analogue of fitting `coxph()` on the pooled data, without
#'   ever centralising individual-level records.
#' @references Chongliang Luo, et al. "ODACH: A One-shot Distributed
#'   Algorithm for Cox model with Heterogeneous Multi-center Data".
#'   medRxiv, 2021, \doi{10.1101/2021.04.18.21255694}
#' @importFrom DSI datashield.aggregate datashield.connections_find
#' @author Ali Farnudi
#' @export
ds.design <- function(
    x,
    site_names,
    control,
    datasources = NULL) {
    lead_site <- site_names[1]

    if (is.null(control$method)) {
        control$method <- "Cohort"
    }

    if (is.null(datasources)) {
        datasources <- DSI::datashield.connections_find()
    }
    .check_datasources(datasources)


    #ask each site to estimate the coxph() locally on the data and share their estimationa and variance for meta-analysis calculations
    control_text <- paste(deparse(control, width.cutoff = 500L), collapse = "")
    control_hex <- paste(
        sprintf("%02x", as.integer(charToRaw(control_text))),
        collapse = ""
    )
    cally <- call("design.initiateDS", x, control_hex)
    inits <- DSI::datashield.aggregate(datasources, cally)

    bhat <- do.call(rbind, lapply(inits, `[[`, "bhat_i"))
    vbhat <- do.call(rbind, lapply(inits, `[[`, "Vhat_i"))
    beta_meta <- apply(bhat / vbhat, 2, function(x) sum(x, na.rm = TRUE)) / apply(1 / vbhat, 2, function(x) sum(x, na.rm = TRUE))

    #ask each site to use the meata-analysis estimate and calcualte the first and second derivatives of the local loglikeliehood funciton and return estimates.
    control$beta_init = beta_meta
    control_text <- paste(deparse(control, width.cutoff = 500L), collapse = "")
    control_hex <- paste(
        sprintf("%02x", as.integer(charToRaw(control_text))),
        collapse = ""
    )

    cally <- call("design.deriveDS", x, control_hex)
    derivatives <- DSI::datashield.aggregate(datasources, cally)
    # px <- derivatives[[1]]$beta_init
    px <- length(derivatives[[1]]$bbar)
    K = length(control$sites)
    S_i_sum = array(NA,c(px,px, K))
    logL_all_D1 <- rep(0, px)
    logL_all_D2 <- matrix(0, px, px)
    N <- 0
    for(i in 1:K){ 
        S_i_sum[,,i] <- derivatives[[i]]$S_i
        logL_all_D1 <- logL_all_D1 + derivatives[[i]]$logL_D1
        logL_all_D2 <- logL_all_D2 + matrix(unlist(derivatives[[i]]$logL_D2), px, px)
        N <- N + derivatives[[i]]$site_size
    }
    control$S_i_sum = apply(S_i_sum,c(1,2),sum,na.rm=T) 
    control$logL_all_D1 <- logL_all_D1
    control$logL_all_D2 <- logL_all_D2
    control$N <- N


    control_text <- paste(deparse(control, width.cutoff = 500L), collapse = "")
    control_hex <- paste(
        sprintf("%02x", as.integer(charToRaw(control_text))),
        collapse = ""
    )


    lead_site_index <- which(lead_site==names(datasources))
    cally <- call("design.estimateDS", x, control_hex)
    estimates <- DSI::datashield.aggregate(conns=datasources[[lead_site_index]], cally)
    
    return(estimates)
}
