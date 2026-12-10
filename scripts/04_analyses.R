# Step 4: run every analysis and write the results the website reads.
library(data.table)
for (f in list.files("R", "\\.R$", full.names = TRUE)) source(f)

current <- load_season(CURRENT)
past <- sapply(FULL, load_season, simplify = FALSE)
through <- through_date(current)
current_tg <- team_games(current)
past_tg <- lapply(past, team_games)

ratings <- build_ratings(current_tg, past_tg)
write_result("ratings", ratings[names(ratings) != "fit"], through)
cat("Ratings: lambda", ratings$lambda, "\n")
print(ratings$test$errors)
print(ratings$teams, digits = 3, nrows = 40)
