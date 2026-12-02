# Simulate a tricot trial ranked on several traits, with a known product
# profile outcome
# Status: draft, run in the continuous integration only
#
# Twelve entries and a check. Each farmer gets three entries and ranks them
# for yield, grain size, grain colour, disease resistance and overall
# preference. Trait utilities follow the true log-worths below plus Gumbel
# noise, which is the Plackett-Luce model. Overall preference is a weighted
# sum of the trait utilities, with colour and grain size weighing most, so
# the simulated farmers choose on market traits rather than on disease.
#
# Entry 01 beats the check on every trait and should pass the gate.
# Entry 02 yields more than the check but has small grains, so it should
# fail the gate on grain size although its yield is the best of all.
# Entries 03 to 12 are close to the check.

simulate_profile_trial = function(n_farms = 600, seed = 2026) {

  set.seed(seed)
  items = c("Check", sprintf("Entry %02d", 1:12))
  traits = c("yield_rank", "grain_size", "grain_color", "disease_resistance")

  lw = matrix(stats::rnorm(length(items) * length(traits), sd = 0.15),
              nrow = length(items), dimnames = list(items, traits))
  lw["Check", ] = 0
  lw["Entry 01", ] = c(0.8, 0.6, 0.6, 0.6)
  lw["Entry 02", ] = c(1.2, -1.0, 0.2, 0.2)

  # weights of each trait in overall preference
  b = c(yield_rank = 0.3, grain_size = 0.6, grain_color = 0.8, disease_resistance = 0.1)

  gumbel = function(n) -log(-log(stats::runif(n)))

  rows = lapply(seq_len(n_farms), function(f) {
    g = sample(items, 3)
    u = sapply(traits, function(tr) lw[g, tr] + gumbel(3))
    overall = as.vector(u %*% b) + gumbel(3)
    out = lapply(c(traits, "overall_performance"), function(tr) {
      x = if (tr == "overall_performance") overall else u[, tr]
      data.frame(season = ifelse(f <= n_farms / 2, "A", "B"),
                 site_id = sprintf("S%04d", f), trait = tr, moment_days = 90,
                 genotype = g, rank = rank(-x), stringsAsFactors = FALSE)
    })
    do.call(rbind, out)
  })
  dat = do.call(rbind, rows)

  tpp = data.frame(tpp_id = "TPP-SIM",
                   tpp_trait = c("Yield", "Kernel size", "Kernel colour", "Disease resistance"),
                   requirement = c("Essential: Improve", "Essential: Maintain",
                                   "Essential: Maintain", "Nice to Have"),
                   stringsAsFactors = FALSE)
  tmap = data.frame(tricot_trait = traits, tpp_trait = tpp$tpp_trait,
                    stringsAsFactors = FALSE)

  attr(dat, "truth") = list(logworth = lw, overall_weights = b)
  list(rankings = dat, tpp = tpp, tmap = tmap, check = "Check")
}
