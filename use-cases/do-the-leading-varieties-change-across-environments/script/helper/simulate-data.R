# Simulate tricot data in which the leading varieties may change places
# between environments
#
# The truth built into the simulation
#   - Participants are spread over three trials, and each trial spans three
#     environments (for example seasons set by planting date), so trial and
#     environment are not the same thing.
#   - Each participant ranks three of eleven items (ten varieties and a
#     check) for three traits. The traits share the same worth, with a
#     small trait-specific deviation, so they can be pooled.
#   - Variety 01 and Variety 02 lead. With scenario = "leaders" they swap
#     places in environment E3 and every other variety keeps its worth.
#     With scenario = "others" the five weakest varieties reverse their
#     order in E3 and the leaders keep theirs, which a test over all
#     varieties picks up and a test on the leaders should not. With
#     scenario = "none" nothing changes between environments.
#   - Each participant has a rainfall value that depends on the environment
#     and a farm size that does not, for the tree.

simulate_tricot = function(n = 900,
                           scenario = c("leaders", "others", "none"),
                           swap = 0.9,
                           seed = 2026) {

  scenario = match.arg(scenario)
  set.seed(seed)

  items = c("Check", paste("Variety", sprintf("%02d", 1:10)))
  traits = c("germination", "yield", "overall")
  envs = c("E1", "E2", "E3")

  trial = sample(c("T1", "T2", "T3"), n, replace = TRUE)
  environment = sample(envs, n, replace = TRUE)

  base = stats::setNames(c(0, 1.0, 0.9, seq(0.5, -1.0, length.out = 8)), items)

  lw = matrix(base, nrow = length(items), ncol = length(envs),
              dimnames = list(items, envs))
  if (scenario == "leaders") {
    lw["Variety 01", "E3"] = base[["Variety 01"]] - swap
    lw["Variety 02", "E3"] = base[["Variety 02"]] + swap / 2
  }
  if (scenario == "others") {
    weak = paste("Variety", sprintf("%02d", 6:10))
    lw[weak, "E3"] = rev(base[weak])
  }

  trait_dev = matrix(stats::rnorm(length(items) * length(traits), 0, 0.1),
                     nrow = length(items), dimnames = list(items, traits))

  alloc = t(replicate(n, sample(items, 3)))

  gumbel = function(n) -log(-log(stats::runif(n)))

  rows = vector("list", n * length(traits))
  k = 0
  for (i in seq_len(n)) {
    for (tr in traits) {
      u = lw[alloc[i, ], environment[i]] + trait_dev[alloc[i, ], tr] + gumbel(3)
      k = k + 1
      rows[[k]] = data.frame(id = sprintf("P%04d", i), trial = trial[i],
                             environment = environment[i], trait = tr,
                             item = alloc[i, ], rank = rank(-u))
    }
  }
  dat = do.call("rbind", rows)

  participants = data.frame(
    id = sprintf("P%04d", seq_len(n)),
    trial = trial,
    environment = environment,
    rainfall = round(c(E1 = 420, E2 = 560, E3 = 700)[environment] +
                       stats::rnorm(n, 0, 40)),
    farm_size = round(exp(stats::rnorm(n, 0, 0.5)), 2)
  )

  attr(dat, "participants") = participants
  attr(dat, "log_worth") = lw
  attr(dat, "scenario") = scenario

  dat

}

