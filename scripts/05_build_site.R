# Step 5: build the website from the results.
library(data.table)
for (f in list.files("R", "\\.R$", full.names = TRUE)) source(f)

built <- build_site(read_results("data/results"), "site", jsonlite::fromJSON("site_config.json"))
cat("Built", length(built), "pages:", paste(built, collapse = ", "), "\n")
