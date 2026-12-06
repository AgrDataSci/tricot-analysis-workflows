# Data

`script/helper/simulate-data.R` generates 800 participants in two segments, market-oriented (40%) and subsistence-oriented (60%). Segments differ, with overlap, in farm size, share of harvest sold and distance to market. Household head is unrelated to segment. Each segment ranks eight varieties with its own Plackett-Luce worth, and the two worth vectors are reversed. With `heterogeneity = FALSE` both segments share the same worth. The true segment is stored in `attr(dat, "segment")`.

To use your own data, place it in this folder, document it here (variables, units, source and licence), and replace the simulation call in `script/01-analysis.R` with a call that reads it.

`synthetic-tricot.csv` and `data/synthetic-known-groups.csv` is the same data written by `tests/make-reference.R`. The Python translation reads it, since NumPy cannot reproduce R's random numbers. The R tests check that it still matches the simulation.
