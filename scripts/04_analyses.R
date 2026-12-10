# Step 4: run every analysis and write the results the website reads.
library(data.table)
for (f in list.files("R", "\\.R$", full.names = TRUE)) source(f)
run_analyses(load_season(CURRENT), sapply(FULL, load_season, simplify = FALSE))
