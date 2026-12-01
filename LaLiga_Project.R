library(tidyverse)

# Import the 2024-25 La Liga dataset

# Read the saved copy so the report renders without internet
laliga <- read_csv("data/raw/laliga_results_2024_25.csv")


# Initial Data Inspection


# Examine the first six observations
head(laliga)

# Check the dimensions
dim(laliga)

# Examine variable names
names(laliga)

# Check for duplicate observations
sum(duplicated(laliga))


# Data Cleaning and Wrangling

laliga_new <- laliga %>%
  select(Date, HomeTeam, AwayTeam, FTHG, FTAG, FTR)

# Check for missing values in relevant variables
colSums(is.na(laliga_new))

# Check team names
unique(laliga_new$HomeTeam)


# Home matches

home_matches <- laliga_new %>%
  filter(HomeTeam %in% c("Barcelona", "Real Madrid")) %>%
  mutate(
    Team = HomeTeam,
    Opponent = AwayTeam,
    Goals_Scored = FTHG,
    Goals_Conceded = FTAG,
    Location = "Home",
    Result = case_when(
      FTR == "H" ~ "Win",
      FTR == "D" ~ "Draw",
      FTR == "A" ~ "Loss"
    )
  )

# Away matches

away_matches <- laliga_new %>%
  filter(AwayTeam %in% c("Barcelona", "Real Madrid")) %>%
  mutate(
    Team = AwayTeam,
    Opponent = HomeTeam,
    Goals_Scored = FTAG,
    Goals_Conceded = FTHG,
    Location = "Away",
    Result = case_when(
      FTR == "A" ~ "Win",
      FTR == "D" ~ "Draw",
      FTR == "H" ~ "Loss"
    )
  ) 
all_matches <- bind_rows(home_matches, away_matches)

all_matches %>%
  group_by(Team) %>%
  summarise(
    Scored = mean(Goals_Scored),
    Conceded = mean(Goals_Conceded)
  ) %>%
  pivot_longer(Scored:Conceded,
               names_to = "Performance",
               values_to = "Goals") %>%
  ggplot(aes(Team, Goals, fill = Performance)) +
  geom_col(position = "dodge") +
  labs(title = "Barcelona vs. Real Madrid",
       x = "Team", y = "Average Goals Per Game") +
  theme_minimal()
