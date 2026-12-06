# Write the reference outputs that the Python translation is checked against
#   Rscript tests/make-reference.R
#
# The R workflow is the source of truth. This script writes the synthetic
# rankings and climate, every resample, permutation and fold R draws, and
# the outputs of the R functions, to files that tests/test_python_parity.py
# reads. The Python functions take the same draws, so they agree exactly.
# k-means is the exception, its partition is compared, not its stability.
# The resampling counts are small to keep the tests fast. Run this script
# after any change to the R functions or the simulation, and commit the
# files it writes. The R test "the committed reference matches the R
# workflow" fails until you do.

source("script/helper/functions.R")
source("script/helper/simulate-data.R")
source("script/helper/envirotypes.R")

REF_DATA = list("synthetic-concept-rankings.csv" = "dat")
REF_DRAWS = c("curve", "equal_n", "perms", "folds", "boot", "cross")
ref_B = 5
ref_sizes = c(50, 100, 200)
ref_points = sprintf("P%02d", 1:12)
ref_zone = rep(c("wet", "dry"), each = 6)

# sample(x, m) on a vector of length above one is x[sample.int(length(x), m)]
draws_of = function(f, B) do.call("rbind", lapply(seq_len(B), function(b) f(b)))

reference_inputs = function() {
  dat = simulate_segments()
  ord = as_ordered(dat)
  d = dat[attr(ord, "rows"), ]
  n = nrow(ord)
  seg = as.character(d$segment)
  groups = c(list(pooled = seq_len(n)), split(seq_len(n), seg))

  set.seed(1)
  curve = do.call("rbind", lapply(ref_sizes, function(m) draws_of(function(b)
    data.frame(n = m, b = b, row = sample(n, m)), ref_B)))

  set.seed(1)
  equal_n = do.call("rbind", lapply(names(groups), function(g) {
    idx = groups[[g]]
    s1 = draws_of(function(b) data.frame(group = g, kind = "single", b = b,
                                         row = sample(idx, 200)), ref_B)
    s2 = draws_of(function(b) data.frame(group = g, kind = "split", b = b,
                                         row = sample(idx, 400)), ref_B)
    rbind(s1, s2)
  }))

  set.seed(1)
  perms = draws_of(function(b) data.frame(b = b, row = sample.int(n)), ref_B)

  set.seed(1)
  folds = draws_of(function(b) data.frame(b = b, fold = sample(n) %% 10 + 1), 2)

  set.seed(1)
  boot = do.call("rbind", lapply(names(groups), function(g) {
    idx = groups[[g]]
    draws_of(function(b) data.frame(group = g, b = b,
                                    row = sample(idx, length(idx), replace = TRUE)), ref_B)
  }))

  ia = which(d$noise == "x")
  ib = which(d$noise == "y")
  set.seed(1)
  cross = do.call("rbind", lapply(c(50, 100), function(m) draws_of(function(b) {
    rbind(data.frame(n = m, b = b, set = "x", pos = sample.int(length(ia))),
          data.frame(n = m, b = b, set = "y", pos = sample.int(length(ib))))
  }, ref_B)))

  clim = simulate_climate(ref_points, ref_zone)
  clim$rain$precip_mm = round(clim$rain$precip_mm, 2)
  clim$temp$tmax_c = round(clim$temp$tmax_c, 2)
  clim$temp$tmin_c = round(clim$temp$tmin_c, 2)

  list(dat = dat, curve = curve, equal_n = equal_n, perms = perms, folds = folds,
       boot = boot, cross = cross, clim = clim)
}

reference_outputs = function(inp) {
  ord = as_ordered(inp$dat)
  d = inp$dat[attr(ord, "rows"), ]
  e = pl_estimates(ord, 8)
  r = repeatability(e$est, e$var)
  cov = data.frame(sold = ifelse(d$segment == "market", 70, 15) +
                     rep(c(-3, 0, 3), length.out = nrow(d)),
                   land = exp(ifelse(d$segment == "market", 1.2, 0.2) +
                                rep(c(-0.2, 0, 0.2), length.out = nrow(d))))
  hh = build_segments(cov, k = 2, log = "land")
  ind = climate_indices(inp$clim$rain, inp$clim$temp)
  env = envirotypes(ind, k = 2)
  list(ordered = data.frame(best = ord[, 1], middle = ord[, 2], worst = ord[, 3]),
       ordered_info = data.frame(dropped = attr(ord, "dropped"), n = nrow(ord)),
       estimates = data.frame(est = e$est, var = e$var),
       repeatability = data.frame(repeatability = as.numeric(r), sigma2 = attr(r, "sigma2"),
                                  cullis = as.numeric(repeatability(e$est, e$var, cullis = TRUE))),
       curve = repeatability_curve(ord, sizes = ref_sizes, B = ref_B),
       individual_fit = individual_fit(ord, d$segment),
       segment_test = segment_test(ord, d$segment, B = ref_B),
       cv_gain = cv_gain(ord, d$segment, reps = 2),
       equal_n = equal_n(ord, d$segment, m = 200, B = ref_B),
       reliability = benchmark_reliability(ord, ref = "C4", segment = d$segment, B = ref_B),
       cross = cross_dataset_similarity(ord, d$noise, sizes = c(50, 100), B = ref_B),
       household_segments = data.frame(segment = hh$segment),
       household_profile = hh$profile,
       indices = ind,
       screen = data.frame(variable = names(screen_indices(ind)$cv),
                           cv = unname(screen_indices(ind)$cv)),
       envirotypes = data.frame(id = names(env$envirotype), envirotype = unname(env$envirotype)))
}

write_reference = function(x, name) {
  num = vapply(x, is.double, logical(1))
  x[num] = lapply(x[num], signif, digits = 12)
  utils::write.csv(x, file.path("tests/reference", paste0(name, ".csv")),
                   row.names = FALSE)
}

if (sys.nframe() == 0L) {
  inp = reference_inputs()
  utils::write.csv(inp$dat, "data/synthetic-concept-rankings.csv", row.names = FALSE)
  utils::write.csv(inp$clim$rain, gzfile("data/synthetic-rain.csv.gz"), row.names = FALSE)
  utils::write.csv(inp$clim$temp, gzfile("data/synthetic-temperature.csv.gz"), row.names = FALSE)
  dir.create("tests/reference", showWarnings = FALSE)
  for (n in REF_DRAWS) {
    utils::write.csv(inp[[n]], gzfile(file.path("tests/reference",
                                                paste0("draws-", gsub("_", "-", n), ".csv.gz"))),
                     row.names = FALSE)
  }
  ref = reference_outputs(inp)
  for (n in names(ref)) write_reference(ref[[n]], gsub("_", "-", n))
  writeLines(c(paste("R", getRversion()),
               paste("PlackettLuce", utils::packageVersion("PlackettLuce"))),
             "tests/reference/versions.txt")
}
