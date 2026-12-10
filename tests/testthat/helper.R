library(data.table)
for (f in list.files(test_path("..", "..", "R"), "\\.R$", full.names = TRUE)) source(f)
