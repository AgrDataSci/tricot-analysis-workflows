# Tests on synthetic data for "Does this variety fit the product profile?"

library("testthat")

sim = simulate_profile_trial()
dat = sim$rankings
traits = sim$tmap$tricot_trait

test_that("rankings keep one valid ranking per site and drop ties", {
  d = dat[dat$trait == "yield_rank", ]
  d$rank[d$site_id == "S0001"] = 1          # a tie, dropped
  m = trait_matrix(d, "yield_rank")
  expect_false("S0001" %in% rownames(m))
  expect_true(all(apply(m, 1, function(r) all(sort(r[r > 0]) == seq_len(sum(r > 0))))))
})

test_that("the latest valid moment is kept when a trait was ranked twice", {
  d = dat[dat$trait == "yield_rank" & dat$site_id == "S0002", ]
  early = d; early$moment_days = 30; early$rank = rev(early$rank)
  m = trait_matrix(rbind(early, d), "yield_rank")
  expect_equal(unname(m["S0002", d$genotype]), d$rank)
})

test_that("profile weights follow the tiers and sum to one", {
  kt = trait_kendall(dat, traits)
  w = profile_weights(sim$tpp, sim$tmap, kt)
  expect_equal(sum(w$w_profile), 1)
  expect_equal(sum(w$w_farmer), 1)
  expect_equal(w$w_profile[w$tricot_trait == "yield_rank"] /
                 w$w_profile[w$tricot_trait == "disease_resistance"], 3)
})

test_that("traits shared by one profile trait share its tier", {
  tm = rbind(sim$tmap, data.frame(tricot_trait = "pod_yield_rank", tpp_trait = "Yield"))
  kt = data.frame(trait = c(traits, "pod_yield_rank"), kendall_tau = 0.3)
  w = profile_weights(sim$tpp, tm, kt)
  expect_equal(w$w_profile[w$tricot_trait == "yield_rank"],
               w$w_profile[w$tricot_trait == "grain_size"] * 3 / 2 / 2)
})

test_that("the simulated drivers of choice come out on top", {
  kt = trait_kendall(dat, traits)
  expect_equal(kt$trait[1], "grain_color")
  expect_equal(kt$trait[nrow(kt)], "disease_resistance")
})

test_that("the gate passes the all-round entry and fails the small-grained one", {
  kt = trait_kendall(dat, traits)
  rel = do.call(rbind, lapply(traits, function(tr)
    cbind(trait = tr, trait_reliability(trait_matrix(dat, tr), ref = sim$check))))
  gate = profile_gate(rel, profile_weights(sim$tpp, sim$tmap, kt))
  g = gate[gate$genotype == "Entry 01", ]
  expect_true(g$passes)
  g2 = gate[gate$genotype == "Entry 02", ]
  expect_false(g2$passes)
  expect_match(g2$fails, "grain_size")
  # Entry 02 has the best yield, yet farmer weights rank it below Entry 01
  expect_gt(g$index_farmer, g2$index_farmer)
  # nice-to-have traits never gate
  expect_false(any(grepl("disease_resistance", gate$fails)))
})

test_that("reliability recovers the simulated order against the check", {
  r = trait_reliability(trait_matrix(dat, "yield_rank"), ref = sim$check)
  expect_gt(r$reliability[r$genotype == "Entry 02"], 0.7)
  expect_equal(r$reliability[r$genotype == "Check"], 0.5)
})

test_that("the committed reference matches the R workflow", {
  # The Python translation is checked against these files. When the R
  # functions or the simulation change, run Rscript tests/make-reference.R
  # and commit the result.
  ref_dir = file.path(usecase_root, "tests/reference")
  plain = function(x) {
    x = as.data.frame(x, stringsAsFactors = FALSE)
    x = data.frame(as.list(x), check.names = FALSE, stringsAsFactors = FALSE)
    x[] = lapply(x, function(v) if (is.factor(v) || inherits(v, "Date")) as.character(v) else if (is.numeric(v)) as.vector(unclass(v)) else v)
    rownames(x) = NULL
    x
  }
  c_order = function(x) {
    ch = names(x)[vapply(x, is.character, logical(1))]
    if (length(ch)) x = x[do.call(order, c(unname(as.list(x[ch])), method = "radix")), , drop = FALSE]
    rownames(x) = NULL
    x
  }
  inp = reference_inputs()
  for (f in names(REF_DATA)) {
    csv = utils::read.csv(file.path(usecase_root, "data", f), stringsAsFactors = FALSE)
    expect_equal(csv, plain(inp[[REF_DATA[[f]]]][names(csv)]), label = f)
  }
  old = setwd(usecase_root)
  on.exit(setwd(old), add = TRUE)
  ref = reference_outputs(inp)
  for (n in names(ref)) {
    f = file.path(ref_dir, paste0(gsub("_", "-", n), ".csv"))
    y = plain(ref[[n]])
    cls = vapply(y, function(v) if (is.character(v)) "character" else if (is.double(v)) "numeric" else NA_character_, "")
    got = utils::read.csv(f, stringsAsFactors = FALSE, check.names = FALSE,
                          colClasses = cls)
    # genotype names sort differently between locales, so rows are put in
    # C-locale order on both sides before they are compared
    expect_equal(c_order(got), c_order(y), tolerance = 1e-6, ignore_attr = TRUE,
                 label = f)
  }
})
