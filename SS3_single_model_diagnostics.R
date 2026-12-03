## ----setup, include = FALSE---------------------------------------------------------------
# USER SETTINGS -------------------------------------------------------------
retro_file <- "~/GitHub/Stock-Synthesis-course/Models/Benchmark_baseline_modified/retro5.Rdata"
has_age_data <- FALSE       # FALSE = length only; TRUE = length and age
composition_fleets <- NULL  # NULL = all fleets with composition data
# composition_fleets <- c("TUR_East_TBB", "Survey_Aut")  # exact fleet names
# ---------------------------------------------------------------------------

knitr::opts_chunk$set(echo = TRUE, message = FALSE, warning = FALSE, fig.align = "center", dpi = 90,
                      fig.width = 9, fig.height = 5.5)


## ----data---------------------------------------------------------------------------------
#remotes::install_github("Henning-Winker/ss3diags2")
library(ss3diags2)
library(ggplot2)
load(retro_file)
# r4ss::SSgetoutput() list of the reference run and retrospective peels
model <- retroModels[[1]]
ss3_fleets(model)


## ----data-overview, fig.height = 4--------------------------------------------------------
catch <- ss3_catch(model)
idx   <- ss3_indices(model)
lfd   <- ss3_lencomp(model)                  # observed numbers at length by fleet and sex
lfx   <- ss3_lencomp(model, what = "exp")    # expected
ss3plot_data(catch = catch, indices = idx, lencomp = lfd)

# Discover length fleets from the native composition object.
length_fleets <- names(lfd)
# r4ss stores marginal age compositions separately from conditional age-at-length.
age_available <- isTRUE(has_age_data) && is.data.frame(model$agedbase) &&
  nrow(model$agedbase) > 0L
age_ids <- if (age_available) sort(unique(as.integer(as.character(model$agedbase$Fleet)))) else integer(0)
age_fleets <- model$FleetNames[age_ids]

if (is.null(composition_fleets)) {
  len_plot_fleets <- length_fleets
  age_plot_fleets <- age_ids
} else {
  unknown <- setdiff(composition_fleets, union(model$FleetNames, length_fleets))
  if (length(unknown)) stop("Unknown fleet name(s): ", paste(unknown, collapse = ", "))
  len_plot_fleets <- intersect(length_fleets, composition_fleets)
  age_plot_fleets <- age_ids[age_fleets %in% composition_fleets]
}
stopifnot(all(len_plot_fleets %in% names(lfx)))
length_fleets  # available length composition fleets
len_plot_fleets  # selected length composition fleets
if (has_age_data) age_fleets


## ----catch, fig.height = 4----------------------------------------------------------------
ss3plot_catch(catch)


## ----nsamp, fig.height = 4----------------------------------------------------------------
ss3plot_nsamp(lfd)


## ----lhpar--------------------------------------------------------------------------------
lh <- ss3_lhpar(model)
lh


## ----growth, fig.height = 4.5-------------------------------------------------------------
ss3plot_growth(model, lfd = lfd)
ss3plot_growth(lh, maxage = model$accuage)


## ----sel, fig.height = 4------------------------------------------------------------------
ss3plot_sel(ss3_sel(model))
ss3plot_sel(ss3_sel(model, "age"))


## ----sr, fig.height = 4-------------------------------------------------------------------
ss3plot_sr(model)
ss3plot_sr(model, type = "devs")


## ----idx-fit, fig.height = 4--------------------------------------------------------------
ss3plot_indices(idx, fit = ss3_indices(model, what = "exp"))


## ----len-pooled, fig.height = 4.5---------------------------------------------------------
if (length(len_plot_fleets)) {
  ss3plot_comps(lfd[len_plot_fleets], fit = lfx[len_plot_fleets])
} else {
  cat("No length-composition fleets selected.\n")
}


## ----len-annual, fig.height = 9, results = "asis"-----------------------------------------
for (fleet in len_plot_fleets) {
  cat("\n\n### ", fleet, "\n\n", sep = "")
  print(ss3plot_comps(lfd[fleet], fit = lfx[fleet], type = "annual"))
  cat("\n\n")
}


## ----len-mean, fig.height = 4.5-----------------------------------------------------------
if (length(len_plot_fleets)) {
  ss3plot_comps(lfd[len_plot_fleets], fit = lfx[len_plot_fleets], type = "mean")
}


## ----ridges, fig.height = 7, results = "asis"---------------------------------------------
for (fleet in len_plot_fleets) {
  cat("\n\n### ", fleet, " — all years\n\n", sep = "")
  print(ss3plot_ridges(lfd[fleet], fit = lfx[fleet], type = "both", lhpar = lh))
  cat("\n\n")
}


## ----ridges-last5, fig.height = 6, results = "asis"---------------------------------------
ey <- model$endyr
for (fleet in len_plot_fleets) {
  cat("\n\n### ", fleet, " — last five assessment years\n\n", sep = "")
  observed <- lfd[[fleet]]
  # A year is usable if the native observed FLQuant has positive composition data.
  observed_years <- as.integer(dimnames(observed)$year)[
    apply(as.array(observed), 2, function(z) any(is.finite(z) & z > 0))
  ]
  years <- intersect((ey - 4):ey, observed_years)
  if (length(years)) {
    print(ss3plot_ridges(lfd[fleet], fit = lfx[fleet], type = "both", lhpar = lh,
                         years = years, cohort_by = 1))
  } else {
    cat("No observed length compositions in the last five assessment years.\n")
  }
  cat("\n\n")
}




## ----sexratio, fig.height = 4, eval = FALSE-----------------------------------------------
# ss3plot_sexratio(lfd, fit = lfx)
# ss3plot_sexratio(lfd, fit = lfx, type = "year")


## ----runs---------------------------------------------------------------------------------
ss3_runs(model)                    # indices
ss3_runs(model, quant = "len")     # mean length
if (age_available) ss3_runs(model, quant = "age")  # mean age


## ----runs-plot, fig.height = 4------------------------------------------------------------
ss3plot_runs(model)
ss3plot_runs(model, quant = "len")
if (age_available) print(ss3plot_runs(model, quant = "age"))


## ----jres, fig.height = 4-----------------------------------------------------------------
ires <- ss3_iresid(model)
ss3plot_jres(ires)


## ----osa, fig.height = 6------------------------------------------------------------------
r <- ss3_resid(model)
ss3plot_resid(r, lhpar = lh, test = TRUE)


## ----osa-qq, fig.height = 4---------------------------------------------------------------
ss3plot_resid(r, type = "qq")


## ----francis, fig.height = 4--------------------------------------------------------------
fr <- ss3_francis(model)
fr
ss3plot_francis(fr)


## ----retro, fig.height = 6----------------------------------------------------------------
rt <- ss3_retro(retroModels)
ss3_mohn(rt, c("SSB", "F", "B/Btgt", "F/Ftgt"))
ss3plot_retro(rt, type = c("SSB", "F", "B/Btgt", "F/Ftgt"), ci = 0.95)


## ----hindcast, fig.height = 4-------------------------------------------------------------
hc <- ss3_hindcast(retroModels)
hc$mase
ss3plot_hcxval(hc, ncol=3)


## ----hindcast-len, fig.height = 4---------------------------------------------------------
hcl <- ss3_hindcast(retroModels, quant = "len")
hcl$mase
ss3plot_hcxval(hcl)




## ----stk----------------------------------------------------------------------------------
stk <- ss3stk(model, output = "iters", iters = 1000)
stk@refpts


## ----trj, fig.height = 6------------------------------------------------------------------
ss3plot_trj(stk)


## ----kobe, fig.height = 5, fig.width = 6.5------------------------------------------------
ss3plot_kobe(stk)


## ----summary, fig.height = 9, fig.width = 10----------------------------------------------
ss3plot(model, iters = 1000, lag = 1)


## ----production, fig.height = 4.5---------------------------------------------------------
ss3plot_production(ss3stk(model))


## ----fa, fig.height = 4-------------------------------------------------------------------
ss3plot_fa(ss3_fa(model))
ss3plot_partialF(ss3_partialF(model))


## ----impact, fig.height = 4---------------------------------------------------------------
imp <- ss3_impact(model)
ss3plot_impact(imp)


## ----impact-check-------------------------------------------------------------------------
head(imp$check)
tail(imp$check)


## ----mvln, fig.height = 6-----------------------------------------------------------------
mv <- ss3mvln(model, mc = 1000)
ss3plot_flqs(mv$flqs, worms = 5)


## ----flicc, eval=FALSE--------------------------------------------------------------------
# inp <- ss2flicc(model)
# names(inp)

