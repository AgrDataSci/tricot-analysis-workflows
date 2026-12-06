# Write the reference outputs that the Python translation is checked against
#   Rscript tests/make-reference.R
#
# The R workflow is the source of truth. This script writes the synthetic
# on-farm yields and rankings, the farms R resamples in breakthrough_table(),
# and the outputs of the R functions, to files that
# tests/test_python_parity.py reads. Run it after any change to the R
# functions or the simulation, and commit the files it writes. The R test
# "the committed reference matches the R workflow" fails until you do.

source("script/helper/functions.R")
source("script/helper/simulate-data.R")

REF_DATA = list("synthetic-on-farm-yield.csv" = "dat")
REF_DRAWS = c("boot")
ref_nboot = 20

reference_inputs = function() {
  dat = simulate_breakthrough()
  # the farms breakthrough_table() resamples, in the order it draws them
  d = dat[!is.na(dat$yield), ]
  set.seed(1)
  d$key = paste(d$trial, d$farm, sep = "::")
  keys = split(d$key[!duplicated(d$key)], d$trial[!duplicated(d$key)])
  boot = do.call("rbind", lapply(seq_len(ref_nboot), function(i) {
    data.frame(boot = i, key = unlist(lapply(keys, function(k)
      sample(k, length(k), replace = TRUE)), use.names = FALSE))
  }))
  list(dat = dat, boot = boot)
}

reference_outputs = function(inp) {
  tab = suppressMessages(breakthrough_table(inp$dat, "Check", threshold = 0.25,
                                            nboot = ref_nboot))
  con = suppressMessages(trial_contrasts(inp$dat, "Check"))
  list(contrasts = con,
       breakthrough = tab,
       preference = preference_reliability(inp$dat, "Check"),
       sigma2 = data.frame(sigma2 = attr(con, "sigma2")))
}

write_reference = function(x, name) {
  num = vapply(x, is.double, logical(1))
  x[num] = lapply(x[num], signif, digits = 12)
  utils::write.csv(x, file.path("tests/reference", paste0(name, ".csv")),
                   row.names = FALSE)
}

if (sys.nframe() == 0L) {
  inp = reference_inputs()
  utils::write.csv(inp$dat, "data/synthetic-on-farm-yield.csv", row.names = FALSE)
  dir.create("tests/reference", showWarnings = FALSE)
  utils::write.csv(inp$boot, gzfile("tests/reference/draws-boot.csv.gz"), row.names = FALSE)
  ref = reference_outputs(inp)
  for (n in names(ref)) write_reference(ref[[n]], gsub("_", "-", n))
  writeLines(c(paste("R", getRversion()),
               paste("PlackettLuce", utils::packageVersion("PlackettLuce")),
               paste("gosset", utils::packageVersion("gosset"))),
             "tests/reference/versions.txt")
}
