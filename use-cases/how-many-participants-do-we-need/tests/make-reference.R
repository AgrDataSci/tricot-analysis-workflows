# Write the reference outputs that the Python translation is checked against
#   Rscript tests/make-reference.R
#
# The R workflow is the source of truth. This script writes the synthetic
# data, the rankings that design_curve() simulates and the subsamples that
# naive_subsample_agreement() draws, and the outputs of the R functions, to
# files that tests/test_python_parity.py reads. The Python functions take the
# same draws, so the design curve agrees exactly. Run it after any change to
# the R functions or the simulation, and commit the files it writes. The R
# test "the committed reference matches the R workflow" fails until you do.

source("script/helper/functions.R")
source("script/helper/simulate-data.R")

REF_DATA = list("synthetic-tricot.csv" = "dat")
REF_DRAWS = c("samples", "subs")
ref_nsim = 10

reference_inputs = function() {
  dat = simulate_tricot()
  answered = !is.na(dat$overall_pos) & !is.na(dat$overall_neg)
  R = build_rankings(dat[answered, ])
  truth = stats::coef(PlackettLuce::PlackettLuce(R), log = TRUE)
  truth = truth[!grepl("^tie", names(truth))]
  n_now = sum(answered)
  sizes = sort(unique(c(round(n_now / 2), n_now, 50, nrow(dat), 150)))
  sub_sizes = c(round(n_now / 2), round(0.8 * n_now), n_now - 1)

  # the rankings design_curve() simulates, in the order it simulates them
  set.seed(1)
  samples = do.call("rbind", lapply(sizes, function(n) {
    do.call("rbind", lapply(seq_len(ref_nsim), function(b) {
      m = unclass(simulate_tricot_rankings(truth, n))
      data.frame(n = n, sim = b, m, check.names = FALSE)
    }))
  }))

  # the subsamples naive_subsample_agreement() draws
  set.seed(1)
  subs = do.call("rbind", lapply(sub_sizes, function(n) {
    do.call("rbind", lapply(seq_len(ref_nsim), function(b) {
      data.frame(n = n, sim = b, row = sample.int(n_now, n))
    }))
  }))

  list(dat = dat, R = R, truth = truth, sizes = sizes, sub_sizes = sub_sizes,
       samples = samples, subs = subs)
}

reference_outputs = function(inp) {
  curve = design_curve(inp$truth, sizes = inp$sizes, nsim = ref_nsim, top = 3)
  list(truth = data.frame(item = names(inp$truth), logworth = unname(inp$truth)),
       design_curve = curve,
       n_for_target = data.frame(target = c(0.5, 0.8, 1.1),
                                 n = vapply(c(0.5, 0.8, 1.1), function(t)
                                   n_for_target(curve, t, "p_winner"), integer(1))),
       naive = data.frame(n = inp$sub_sizes,
                          tau = naive_subsample_agreement(inp$R, inp$sub_sizes,
                                                          nsim = ref_nsim)))
}

write_reference = function(x, name) {
  num = vapply(x, is.double, logical(1))
  x[num] = lapply(x[num], signif, digits = 12)
  utils::write.csv(x, file.path("tests/reference", paste0(name, ".csv")),
                   row.names = FALSE)
}

if (sys.nframe() == 0L) {
  inp = reference_inputs()
  utils::write.csv(inp$dat, "data/synthetic-tricot.csv", row.names = FALSE)
  dir.create("tests/reference", showWarnings = FALSE)
  utils::write.csv(inp$samples, gzfile("tests/reference/draws-samples.csv.gz"), row.names = FALSE)
  utils::write.csv(inp$subs, gzfile("tests/reference/draws-subs.csv.gz"), row.names = FALSE)
  ref = reference_outputs(inp)
  for (n in names(ref)) write_reference(ref[[n]], gsub("_", "-", n))
  writeLines(c(paste("R", getRversion()),
               paste("PlackettLuce", utils::packageVersion("PlackettLuce")),
               paste("gosset", utils::packageVersion("gosset"))),
             "tests/reference/versions.txt")
}
