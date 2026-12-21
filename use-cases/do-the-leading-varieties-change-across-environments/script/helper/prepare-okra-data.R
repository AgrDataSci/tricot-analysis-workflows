# Prepare the okra example from tricot-data
#   Rscript script/helper/prepare-okra-data.R            reads tricot-data online
#   Rscript script/helper/prepare-okra-data.R /path/dir  reads local copies
#
# Scientific intent
#   A real case for the use case. The World Vegetable Center ran four
#   farmer-managed okra tricot trials in Benin and Mali between 2022 and
#   2024, published in tricot-data under CC0 1.0
#   (https://doi.org/10.5281/zenodo.17112491). Farmers planted through the
#   year, so the same varieties met both rainy and dry seasons.
#
# What this script keeps
#   Rankings of germination, plant survival and vigour, the three traits
#   recorded in all four trials, at the vegetative stage, and the planting
#   date of each site. Two trials ranked plant survival again at the second
#   and third harvests. Those later rankings are left out so that every
#   trial contributes the same moment, selected by trait and moment rather
#   than by the moment name alone. Sites
#   without a planting date are dropped. Coordinates and the farmers'
#   personal variables are left out because the example does not use them.
#
# The environments
#   Country by season of planting, with the season set from the planting
#   month by the usual calendar. Benin is taken as rainy from April to
#   October and Mali from June to October; other months are dry season,
#   when okra is usually grown near water or irrigated. This is a coarse,
#   documented choice for an example. A study would set environments from
#   climate data at each site (see how-does-climate-shape-performance) and
#   decide them before looking at the rankings.
#
# Limits
#   Seasons and trials overlap. In Benin both seasons come from trial
#   3aec31c2d6e6 and the dry season also from 7314993d7741. In Mali each
#   season comes from one trial. Country, season and trial are therefore
#   partly confounded, and a permutation within trials can only move
#   farmers between the seasons of the Benin trial that spans both.

args = commandArgs(trailingOnly = TRUE)
src = if (length(args) > 0) args[1] else
  "https://raw.githubusercontent.com/AgrDataSci/tricot-data/main/data/okra"

trials = c("okra-BEN-3aec31c2d6e6", "okra-BEN-7314993d7741",
           "okra-MLI-9d74b18afc10", "okra-MLI-2ab3d2834ddc")
traits = c("germination", "plant_survival", "vigor")

rainy_months = list(BEN = 4:10, MLI = 6:10)

rankings = list()
participants = list()

for (tr in trials) {
  j = jsonlite::fromJSON(file.path(src, paste0(tr, ".json")))
  s = j$site_data
  p = j$plot_data

  s$planting_date = as.Date(s$planting_date)
  s = s[!is.na(s$planting_date), ]
  iso = s$country_iso3
  m = as.integer(format(s$planting_date, "%m"))
  rainy = mapply(function(i, mm) mm %in% rainy_months[[i]], iso, m)
  s$season = ifelse(rainy, "rainy", "dry")
  s$environment = paste(iso, s$season)

  participants[[tr]] = data.frame(id = s$site_id, trial = s$trial_id, country = iso,
                                  planting_date = s$planting_date, season = s$season,
                                  environment = s$environment)

  p = p[p$value_type == "rank" & p$trait %in% traits & p$collection_moment == "Vegetative" &
           p$site_id %in% s$site_id, ]
  rankings[[tr]] = data.frame(id = p$site_id, trial = sub("-.*$", "", p$site_id),
                              environment = s$environment[match(p$site_id, s$site_id)],
                              trait = p$trait, item = p$genotype_name,
                              rank = as.numeric(p$value))
}

rankings = do.call("rbind", c(rankings, make.row.names = FALSE))
participants = do.call("rbind", c(participants, make.row.names = FALSE))

# keep sites with at least one ranking of the three traits
participants = participants[participants$id %in% rankings$id, ]

dir.create("data", showWarnings = FALSE)
utils::write.csv(rankings, "data/okra-rankings.csv", row.names = FALSE)
utils::write.csv(participants, "data/okra-participants.csv", row.names = FALSE)

print(table(participants$trial, participants$environment))
