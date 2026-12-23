## code to prepare `DATASET` dataset goes here

library(dplyr)
library(lubridate)

# Downloaded from https://football-data.co.uk/englandm.php.
england_2011_raw <- read.csv('data-raw/E0.csv', stringsAsFactors = FALSE)

england_2011_raw %>%
  select(Date, HomeTeam, AwayTeam, FTHG, FTAG) %>%
  mutate(Date = dmy(Date)) %>%
  rename(home = HomeTeam,
         visitor = AwayTeam,
         hgoal = FTHG,
         vgoal = FTAG) %>%
  mutate(home = ifelse(home == 'Man City', 'Manchester City', home),
         visitor = ifelse(visitor == 'Man City', 'Manchester City', visitor),
         home = ifelse(home == 'Man United', 'Manchester United', home),
         visitor = ifelse(visitor == 'Man United', 'Manchester United', visitor),
         home = ifelse(home == 'West Brom', 'West Bromwich Albion', home),
         visitor = ifelse(visitor == 'West Brom', 'West Bromwich Albion', visitor),
         home = ifelse(home == 'QPR', 'Queens Park Rangers', home),
         visitor = ifelse(visitor == 'QPR', 'Queens Park Rangers', visitor),
         home = ifelse(home == 'Tottenham', 'Tottenham Hotspur', home),
         visitor = ifelse(visitor == 'Tottenham', 'Tottenham Hotspur', visitor),
         home = ifelse(home == 'Bolton', 'Bolton Wanderers', home),
         visitor = ifelse(visitor == 'Bolton', 'Bolton Wanderers', visitor)) %>%
  mutate(result = ifelse(hgoal > vgoal, 'H', 'A'),
         result = ifelse(hgoal == vgoal, 'D', result),) -> england_2011


usethis::use_data(england_2011, overwrite = TRUE)
