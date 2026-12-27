# Phase 11B configuration adapter. Isolated prototype: does not modify the
# frozen shared diagnostic_config.R or any operational renderer.

phase11b_defaults <- function() {
  rp <- ss3_workflow_options()$reference_points
  list(
    reference_points = list(
      biology_window_years = rp$regulated_biology_window_years,
      recruitment_window_years = rp$regulated_recruitment_window_years,
      terminal_dynamic_B0_years = rp$regulated_dynamic_B0_years,
      recruitment_estimator = rp$regulated_recruitment_estimator),
    regime_switch = list(
      minimum_persistence_years = 5L,
      maximum_biology_window_years = 10L,
      maximum_recruitment_window_years = 20L,
      candidate_biology_windows_years = c(5L,10L),
      candidate_recruitment_windows_years = c(10L,15L,20L),
      fixed_biology_window_applicable = TRUE,
      recent_reliable_years = 3L,
      require_leave_one_out_stability = TRUE,
      require_biological_relevance = TRUE,
      minimum_supported_fraction = 1,
      require_finite_se_when_supplied = TRUE,
      loo_shift_tolerance_years = 1L,
      screening = list(method="ss3diags2::ss3_stars",
        stars_L=10L, stars_p=0.10, ar1_null_alpha=0.05,
        null_simulations=1000L, uncertainty_draws=500L,
        loo_null_simulations=200L, seed=1901L,
        support_rule="consecutive eligible annual observations; finite fitted value; finite SE when supplied")))
}

phase11b_merge <- function(x,y) {
  for(n in names(y)) {
    if(is.list(x[[n]]) && is.list(y[[n]])) x[[n]] <- phase11b_merge(x[[n]],y[[n]])
    else x[[n]] <- y[[n]]
  }
  x
}

phase11b_request_overrides <- function(request, base) {
  if(is.null(request) || !nzchar(trimws(request))) return(list())
  text <- tolower(request)
  common <- ss3_diagnostic_config_from_request(request)
  rp <- common$reference_points
  out <- list(reference_points=list(),regime_switch=list(screening=list()))
  explicit_paths <- character()
  bio <- regmatches(text,regexec("\\b([0-9]+)\\s*[- ]year\\s+biology\\s+(?:averaging\\s+)?window\\b",text,perl=TRUE))[[1L]]
  if(length(bio)>1L) { out$reference_points$biology_window_years <- rp$regulated_biology_window_years; explicit_paths <- c(explicit_paths,"reference_points.biology_window_years") }
  recruitment <- regmatches(text,regexec("\\b([0-9]+)\\s*[- ]year\\s+(?:recruitment|productivity)\\s+(?:productivity\\s+)?(?:averaging\\s+)?window\\b",text,perl=TRUE))[[1L]]
  if(length(recruitment)>1L) { out$reference_points$recruitment_window_years <- rp$regulated_recruitment_window_years; explicit_paths <- c(explicit_paths,"reference_points.recruitment_window_years") }
  terminal <- regmatches(text,regexec("\\b([0-9]+)\\s+(?:terminal|last)\\s+(?:fitted\\s+)?assessment years?\\b",text,perl=TRUE))[[1L]]
  if(length(terminal)>1L) { out$reference_points$terminal_dynamic_B0_years <- rp$regulated_dynamic_B0_years; explicit_paths <- c(explicit_paths,"reference_points.terminal_dynamic_B0_years") }
  put_num <- function(pattern, key, integer=TRUE) {
    m <- regmatches(text,regexec(pattern,text,perl=TRUE,ignore.case=TRUE))[[1L]]
    if(length(m)>1L) {
      v <- as.numeric(m[2L]); if(integer) v <- as.integer(v)
      if(key=="minimum_supported_fraction" && v>1) v <- v/100
      screening_keys <- c("stars_L","stars_p","ar1_null_alpha","null_simulations",
        "uncertainty_draws","loo_null_simulations","seed")
      if(key %in% screening_keys) out$regime_switch$screening[[key]] <<- v
      else out$regime_switch[[key]] <<- v
      explicit_paths <<- c(explicit_paths,if(key %in% screening_keys) paste0("regime_switch.screening.",key) else paste0("regime_switch.",key))
    }
  }
  put_num("(?:minimum|min)\\s+(?:regime\\s+)?(?:persistence|duration)(?:\\s+of)?\\s*[:=]?\\s*([0-9]+)\\s*(?:years?|y)","minimum_persistence_years")
  put_num("(?:maximum|max)\\s+(?:regime[- ]based\\s+)?biology(?:\\s+window)?(?:\\s+of)?\\s*[:=]?\\s*([0-9]+)\\s*(?:years?|y)","maximum_biology_window_years")
  put_num("(?:maximum|max)\\s+(?:regime[- ]based\\s+)?recruitment(?:\\s+productivity)?(?:\\s+window)?(?:\\s+of)?\\s*[:=]?\\s*([0-9]+)\\s*(?:years?|y)","maximum_recruitment_window_years")
  put_num("(?:most recent|recent reliable)\\s+([0-9]+)\\s+(?:reliably estimated\\s+)?years?","recent_reliable_years")
  put_num("(?:stars\\s*)?l\\s*[:=]?\\s*([0-9]+)","stars_L")
  put_num("stars\\s*p\\s*[:=]?\\s*([0-9]+(?:\\.[0-9]+)?)","stars_p",FALSE)
  put_num("(?:ar\\s*\\(?1\\)?|ar1)\\s+(?:null\\s+)?(?:alpha|significance(?:\\s+threshold)?)\\s*[:=]?\\s*([0-9]+(?:\\.[0-9]+)?)","ar1_null_alpha",FALSE)
  put_num("([0-9]+)\\s+(?:ar1|null)\\s+simulations?","null_simulations")
  put_num("([0-9]+)\\s+(?:stars\\s+)?uncertainty draws?","uncertainty_draws")
  put_num("([0-9]+)\\s+leave[- ]one[- ]out(?:\\s+null)?\\s+simulations?","loo_null_simulations")
  put_num("seed\\s*[:=]?\\s*([0-9]+)","seed")
  put_num("(?:most recent|recent reliable)\\s+(?:window\\s+of\\s+)?([0-9]+)\\s+(?:reliably estimated\\s+|reliable\\s+)?years?","recent_reliable_years")
  # Optional candidate averaging windows supplied in analyst instructions.
  # These lists are configuration, not methodological defaults.
  parse_window_list <- function(pattern) {
    m <- regmatches(text,regexec(pattern,text,perl=TRUE,ignore.case=TRUE))[[1L]]
    if(length(m)>1L) as.integer(regmatches(m[2L],gregexpr("[0-9]+",m[2L],perl=TRUE))[[1L]]) else NULL
  }
  bio_candidates <- parse_window_list("(?:candidate|test|compare)\\s+biology(?: averaging)? windows?\\s*[:=]?\\s*([^.;]*?)(?:years?|y)")
  rec_candidates <- parse_window_list("(?:candidate|test|compare)\\s+recruitment(?: productivity)?(?: averaging)? windows?\\s*[:=]?\\s*([^.;]*?)(?:years?|y)")
  if(length(bio_candidates)) { out$regime_switch$candidate_biology_windows_years <- bio_candidates; explicit_paths <- c(explicit_paths,"regime_switch.candidate_biology_windows_years") }
  if(length(rec_candidates)) { out$regime_switch$candidate_recruitment_windows_years <- rec_candidates; explicit_paths <- c(explicit_paths,"regime_switch.candidate_recruitment_windows_years") }
  if(grepl("leave[- ]one[- ]out[^.]*disable|disable[^.]*leave[- ]one[- ]out",text)) { out$regime_switch$require_leave_one_out_stability <- FALSE; explicit_paths <- c(explicit_paths,"regime_switch.require_leave_one_out_stability") }
  if(grepl("do not require[^.]*biological relevance|disable[^.]*biological relevance",text)) { out$regime_switch$require_biological_relevance <- FALSE; explicit_paths <- c(explicit_paths,"regime_switch.require_biological_relevance") }
  if(grepl("require[^.]*biological relevance",text) && !grepl("do not require[^.]*biological relevance|disable[^.]*biological relevance",text)) { out$regime_switch$require_biological_relevance <- TRUE; explicit_paths <- c(explicit_paths,"regime_switch.require_biological_relevance") }
  put_num("(?:minimum supported fraction|support fraction)(?:\\s+of)?\\s*[:=]?\\s*([0-9]+(?:\\.[0-9]+)?)%?","minimum_supported_fraction",FALSE)
  if(grepl("fixed biology",text)) { out$regime_switch$fixed_biology_window_applicable <- FALSE; explicit_paths <- c(explicit_paths,"regime_switch.fixed_biology_window_applicable") }
  attr(out,"explicit_paths") <- unique(explicit_paths)
  out
}

phase11b_resolve_config <- function(request=NULL, overrides=NULL, fixed_biology=FALSE,mode=NULL) {
  cfg <- phase11b_defaults()
  if(!is.null(request)) cfg <- phase11b_merge(cfg,phase11b_request_overrides(request,cfg))
  if(!is.null(overrides)) {
    allowed <- names(cfg)
    unknown <- setdiff(names(overrides),allowed)
    if(length(unknown)) stop("Unknown Phase 11B configuration group(s): ",paste(unknown,collapse=", "))
    cfg <- phase11b_merge(cfg,overrides)
  }
  r <- cfg$reference_points; s <- cfg$regime_switch; q <- s$screening
  ints <- c(r$biology_window_years,r$recruitment_window_years,r$terminal_dynamic_B0_years,
    s$minimum_persistence_years,s$maximum_biology_window_years,s$maximum_recruitment_window_years,
    s$recent_reliable_years,s$loo_shift_tolerance_years,q$stars_L,q$null_simulations,
    q$uncertainty_draws,q$loo_null_simulations)
  if(any(!is.finite(ints)) || any(ints<1) || any(ints!=as.integer(ints))) stop("Window, persistence, screening and resampling counts must be positive integers.")
  if(any(!is.finite(c(q$stars_p,q$ar1_null_alpha))) || any(c(q$stars_p,q$ar1_null_alpha)<=0 | c(q$stars_p,q$ar1_null_alpha)>=1)) stop("STARS p and AR(1) null alpha must be between zero and one.")
  if(length(s$candidate_biology_windows_years)<1 || any(!is.finite(s$candidate_biology_windows_years)) || any(s$candidate_biology_windows_years<1) || any(s$candidate_biology_windows_years!=as.integer(s$candidate_biology_windows_years)) ||
     length(s$candidate_recruitment_windows_years)<1 || any(!is.finite(s$candidate_recruitment_windows_years)) || any(s$candidate_recruitment_windows_years<1) || any(s$candidate_recruitment_windows_years!=as.integer(s$candidate_recruitment_windows_years))) stop("Candidate averaging windows must be positive integers.")
  if(!is.finite(s$minimum_supported_fraction) || s$minimum_supported_fraction<=0 || s$minimum_supported_fraction>1) stop("Minimum supported fraction must be in (0, 1].")
  cfg$regime_switch$fixed_biology_window_applicable <- !isTRUE(fixed_biology) && isTRUE(cfg$regime_switch$fixed_biology_window_applicable)
  cfg$explicit_overrides <- overrides
  cfg$request_text <- request
  cfg$explicit_request_paths <- if(is.null(request)) character() else attr(phase11b_request_overrides(request,phase11b_defaults()),"explicit_paths")
  cfg$config_system <- "ss3_workflow_options() + Phase 11B isolated extension"
  if(is.null(mode)) mode <- if(!is.null(request) && grepl("diagnostic[- ]guided|regime[- ]guided",request,ignore.case=TRUE)) "diagnostic_guided" else if(!is.null(overrides) || length(cfg$explicit_request_paths)) "analyst_defined" else "standard_defaults"
  mode <- match.arg(mode,c("standard_defaults","analyst_defined","diagnostic_guided"))
  cfg$operating_mode <- mode
  class(cfg) <- c("phase11b_config","list")
  cfg
}

# Resolve a diagnostic suggestion against the analyst's configured baseline.
# This function never changes the applied value; approval is handled separately
# by the configuration ledger.
phase11b_window_recommendation <- function(config,domain,current_regime_years,
    status=c("DEFAULT","EARLY WARNING","CONFIRMED REGIME")) {
  status <- match.arg(status)
  if(!domain %in% c("biology","recruitment")) stop("domain must be biology or recruitment")
  sw <- config$regime_switch; rp <- config$reference_points
  if(domain=="biology" && !isTRUE(sw$fixed_biology_window_applicable)) {
    return(data.frame(domain=domain,configured_window_years=NA_integer_,recommended_window_years=NA_integer_,
      actually_applied_window_years=NA_integer_,recommendation_vs_baseline="not applicable",stringsAsFactors=FALSE))
  }
  baseline <- if(domain=="biology") rp$biology_window_years else rp$recruitment_window_years
  cap <- if(domain=="biology") sw$maximum_biology_window_years else sw$maximum_recruitment_window_years
  recommendation <- if(status=="CONFIRMED REGIME") min(as.integer(current_regime_years),as.integer(cap)) else as.integer(baseline)
  comparison <- if(recommendation==baseline) "matches configured baseline" else if(recommendation<baseline) "shorter than configured baseline" else "longer than configured baseline"
  data.frame(domain=domain,configured_window_years=as.integer(baseline),recommended_window_years=as.integer(recommendation),
    actually_applied_window_years=as.integer(baseline),recommendation_vs_baseline=comparison,stringsAsFactors=FALSE)
}

phase11b_configuration_ledger <- function(config,recommendations=NULL,analyst_approved=FALSE,reasons=NULL) {
  flatten <- function(x,prefix="") {
    out <- list()
    for(n in names(x)) {
      path <- if(nzchar(prefix)) paste(prefix,n,sep=".") else n
      v <- x[[n]]
      if(is.list(v)) out <- c(out,flatten(v,path))
      else out[[path]] <- if(length(v)>1L) paste(as.character(v),collapse="; ") else as.character(v)
    }
    out
  }
  values <- flatten(config[c("reference_points","regime_switch")])
  standard_values <- flatten(phase11b_defaults()[c("reference_points","regime_switch")])
  explicit_names <- unique(c(names(unlist(config$explicit_overrides,recursive=TRUE)),config$explicit_request_paths))
  rows <- lapply(names(values),function(path) {
    v <- values[[path]]
    fixed_na <- path=="reference_points.biology_window_years" && !isTRUE(config$regime_switch$fixed_biology_window_applicable)
    rec <- if(!is.null(recommendations) && !is.null(recommendations[[path]])) as.character(recommendations[[path]]) else v
    if(fixed_na) rec <- "not applicable"
    applied <- if(isTRUE(analyst_approved)) rec else if(fixed_na) "not applicable" else v
    reason <- if(!is.null(reasons) && !is.null(reasons[[path]])) as.character(reasons[[path]]) else if(fixed_na) "Not applicable: saved assessment uses fixed biological schedules." else if(!identical(rec,v) && isTRUE(analyst_approved)) "Analyst approved the diagnostic recommendation." else if(!identical(rec,v)) "Recommendation differs; configured value retained pending analyst approval." else "No approved diagnostic recommendation to change the configured baseline."
    data.frame(setting=path,stockpilot_standard_default=standard_values[[path]],configured=v,recommended=rec,actually_applied=applied,reason=reason,
      recommendation_approved=isTRUE(analyst_approved),explicitly_configured=path %in% explicit_names,
      operating_mode=config$operating_mode,configuration_system=config$config_system,stringsAsFactors=FALSE)
  })
  do.call(rbind,rows)
}

stars_eval <- function(d,cfg,run_loo=FALSE,truth_start=NA_integer_,loo_all=TRUE,domain="recruitment",biological_relevance=TRUE) {
  sw <- cfg$regime_switch; sc <- sw$screening
  run_one <- function(z, nsim=sc$null_simulations, ndraws=sc$uncertainty_draws, seed=sc$seed) {
    ss3diags2::ss3_stars(z,component=z$component[1],years=z$year,L=sc$stars_L,p=sc$stars_p,
      ndraws=ndraws,nsim=nsim,seed=as.integer(seed))
  }
  st <- run_one(d)
  pnull <- unname(st$null[["P.null"]])
  current_start <- if(nrow(st$regimes)) as.integer(tail(st$regimes$start,1)) else min(d$year)
  found <- nrow(st$shifts)>0L && current_start>min(d$year)
  significant <- found && is.finite(pnull) && pnull < sc$ar1_null_alpha
  ylast <- max(d$year)
  expected_years <- seq.int(current_start,ylast)
  current <- d[d$year %in% expected_years,,drop=FALSE]
  valid_support <- is.finite(current$value)
  if(isTRUE(sw$require_finite_se_when_supplied) && "se" %in% names(current)) valid_support <- valid_support & is.finite(current$se)
  support_fraction <- if(length(expected_years)) sum(valid_support)/length(expected_years) else 0
  supported <- support_fraction>=sw$minimum_supported_fraction
  consecutive <- 0L
  for(y in rev(expected_years)) {
    j<-match(y,current$year)
    if(is.na(j) || !valid_support[j]) break
    consecutive<-consecutive+1L
  }
  persistent <- supported && consecutive>=sw$minimum_persistence_years
  recent_years <- seq.int(ylast-sw$recent_reliable_years+1L,ylast)
  recent_ix <- match(recent_years,d$year)
  recent <- all(!is.na(recent_ix)) && all(d$year[recent_ix]>=current_start) && all(is.finite(d$value[recent_ix]))
  if(isTRUE(sw$require_finite_se_when_supplied) && "se" %in% names(d)) recent <- recent && all(is.finite(d$se[recent_ix]))
  loo_pass <- NA
  loo_stable <- NA_integer_
  if(isTRUE(run_loo) && found && persistent && recent) {
    ix <- if(isTRUE(loo_all)) seq_len(nrow(d)) else which(d$year>=current_start)
    loo_results <- lapply(ix,function(j) {
      z <- d[-j,,drop=FALSE]
      s <- run_one(z,nsim=sc$loo_null_simulations,ndraws=0L,seed=sc$seed+10000L+j)
      p <- unname(s$null[["P.null"]])
      start <- if(nrow(s$regimes)) as.integer(tail(s$regimes$start,1)) else min(z$year)
      has <- nrow(s$shifts)>0L && start>min(z$year)
      cur <- z[z$year>=start,,drop=FALSE]
      yrs <- sort(unique(cur$year)); k<-0L; yl<-max(z$year)
      for(y in rev(yrs)) { if(y==yl-k) k<-k+1L else break }
      good <- has && is.finite(p) && p<sc$ar1_null_alpha &&
        abs(start-current_start)<=sw$loo_shift_tolerance_years && k>=sw$minimum_persistence_years
      data.frame(omitted_year=d$year[j],candidate_start=start,p_ar1_null=p,
        consecutive_current_years=k,stable=good)
    })
    loo_table <- do.call(rbind,loo_results)
    loo_stable <- sum(loo_table$stable)
    loo_pass <- all(loo_table$stable)
  }
  loo_condition <- !isTRUE(sw$require_leave_one_out_stability) || isTRUE(loo_pass)
  relevance_condition <- !isTRUE(sw$require_biological_relevance) || isTRUE(biological_relevance)
  status <- if(!significant) "DEFAULT" else if(persistent && recent && loo_condition && relevance_condition) "CONFIRMED REGIME" else "EARLY WARNING"
  wd <- phase11b_window_recommendation(cfg,domain,consecutive,status)
  result <- data.frame(status=status,found_candidate=found,p_ar1_null=pnull,statistical_evidence=significant,domain=domain,
    candidate_start=if(found) current_start else NA_integer_,true_start=truth_start,
    detection_delay=if(significant && is.finite(truth_start) && abs(current_start-truth_start)<=2L) current_start-truth_start else NA_integer_,
    current_regime_consecutive_years=consecutive,adequate_annual_support=supported,supported_fraction=support_fraction,
    biological_relevance=biological_relevance,biological_relevance_met=relevance_condition,
    persistence_met=persistent,recent_years_met=recent,loo_tested=isTRUE(run_loo)&&found&&persistent&&recent,
    loo_stable_count=loo_stable,loo_total=if(isTRUE(run_loo)&&found&&persistent&&recent) length(if(loo_all) seq_len(nrow(d)) else which(d$year>=current_start)) else NA_integer_,
    true_shift_located=if(is.finite(truth_start)) significant && abs(current_start-truth_start)<=2L else NA,
    loo_robust=loo_pass,configured_window_years=wd$configured_window_years,
    recommended_window_years=wd$recommended_window_years,actually_applied_window_years=wd$actually_applied_window_years,
    recommendation_vs_baseline=wd$recommendation_vs_baseline,stringsAsFactors=FALSE,
    detail=if(!significant) "No statistically screened shift beyond configured AR(1) null." else if(status=="CONFIRMED REGIME") "All configured conditions passed; analyst approval remains required." else "Potential change; one or more persistence, recency, or leave-one-out conditions did not pass.")
  attr(result, "native_stars") <- st
  result
}

