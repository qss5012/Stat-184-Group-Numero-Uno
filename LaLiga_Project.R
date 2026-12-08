library(tidyverse)

#====================================
# Import the 2024-25 La Liga dataset
#====================================

laliga <- read_csv("data/raw/laliga_results_2024_25.csv")

# Read the saved copy so the report renders without internet
laliga <- read_csv("data/raw/laliga_results_2024_25.csv")

#=========================
# Initial Data Inspection
#=========================


# Examine the first six observations
head(laliga)

# Check the dimensions
dim(laliga)

# Examine variable names
names(laliga)

# Check for duplicate observations
sum(duplicated(laliga))


#============================
# Data Cleaning and Wrangling
#============================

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

#=========================
# Combining the Datasets
#=========================

team_matches <- bind_rows(home_matches, away_matches) %>%
  mutate(
    Goal_Difference = Goals_Scored - Goals_Conceded,
    Points = case_when(
      Result == "Win" ~ 3,
      Result == "Draw" ~ 1,
      Result == "Loss" ~ 0
    )
  ) %>%
  select(
    Date, Team, Opponent, Location,
    Goals_Scored, Goals_Conceded,
    Goal_Difference, Result, Points
  )

View(team_matches)


#==================================
# Graph of Goals Scored vs Given Up
#==================================

FTR == "D" ~ "Draw"
FTR == "H" ~ "Loss"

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


#=======================
# Descriptive Statistics
#=======================

team_summary <- team_matches %>%
  group_by(Team) %>%
  summarise(
    Matches = 76,
    Wins = sum(Result == "Win"),
    Draws = sum(Result == "Draw"),
    Losses = sum(Result == "Loss"),
    Total_Points = sum(Points),
    Total_Goals_Scored = sum(Goals_Scored),
    Total_Goals_Conceded = sum(Goals_Conceded),
    Total_Goal_Difference = sum(Goal_Difference),
    Avg_Goals_Scored = mean(Goals_Scored),
    Avg_Goals_Conceded = mean(Goals_Conceded),
    Avg_Goal_Difference = mean(Goal_Difference),
    SD_Goals_Scored = sd(Goals_Scored),
    SD_Goals_Conceded = sd(Goals_Conceded)
  )

View(team_summary)


#==================================
# Confirmatory Statistical Analysis
#==================================

# Separate goals scored by each team
barcelona_goals <- team_matches %>%
  filter(Team == "Barcelona") %>%
  pull(Goals_Scored)

madrid_goals <- team_matches %>%
  filter(Team == "Real Madrid") %>%
  pull(Goals_Scored)

# Check sample sizes
length(barcelona_goals)
length(madrid_goals)

# Check means
mean(barcelona_goals)
mean(madrid_goals)

# Check standard deviations
sd(barcelona_goals)
sd(madrid_goals)

# Check distributions using histograms
hist(barcelona_goals,
     main = "Distribution of Barcelona Goals",
     xlab = "Goals Scored")

hist(madrid_goals,
     main = "Distribution of Real Madrid Goals",
     xlab = "Goals Scored")

# Normal Q-Q plots
qqnorm(barcelona_goals, main = "Barcelona Q-Q Plot")
qqline(barcelona_goals, col = "pink")

qqnorm(madrid_goals, main = "Real Madrid Q-Q Plot")
qqline(madrid_goals, col = "red")


#==========================================
# Hypothesis Test for Offensive Performance
#==========================================

# H₀: $μ_B$ - $μ_R$ = 0
# H₁: $μ_B$ - $μ_R$ > 0

# One-sided two-sample t-test

goals_test <- t.test(
  barcelona_goals,
  madrid_goals,
  alternative = "greater",
  mu = 0,
  var.equal = FALSE,
  conf.level = 0.95
)

# Display hypothesis test results
goals_test



# Extract hypothesis test statistics

goals_test$statistic    # t-statistic
goals_test$parameter    # Degrees of freedom
goals_test$p.value      # P-value
goals_test$estimate     # Sample means

# Difference in average goals scored
mean(barcelona_goals) - mean(madrid_goals)



# Significance level
alpha <- 0.05

# Hypothesis test decision
if (goals_test$p.value < alpha) {
  print("Reject the null hypothesis.")
} else {
  print("Fail to reject the null hypothesis.")
}


#==================================
# Evaluating Defensive Performance
#==================================

barcelona_conceded <- team_matches %>%
  filter(Team == "Barcelona") %>%
  pull(Goals_Conceded)

madrid_conceded <- team_matches %>%
  filter(Team == "Real Madrid") %>%
  pull(Goals_Conceded)

# Check sample sizes
length(barcelona_conceded)
length(madrid_conceded)

# Check means
mean(barcelona_conceded)
mean(madrid_conceded)

# Check standard deviations
sd(barcelona_conceded)
sd(madrid_conceded)

# Check for missing values
sum(is.na(barcelona_conceded))
sum(is.na(madrid_conceded))


#===========================================
# Hypothesis Test for Defensive Performance
#===========================================

# H₀: $μ_B$ - $μ_R$ = 0
# H₁: $μ_B$ - $μ_R$ ≠ 0

conceded_test <- t.test(
  barcelona_conceded,
  madrid_conceded,
  alternative = "two.sided",
  mu = 0,
  paired = FALSE,
  var.equal = FALSE,
  conf.level = 0.95
)

# Display hypothesis test results

conceded_test


# Extract hypothesis test statistics

conceded_test$statistic    # t-statistic
conceded_test$parameter    # Degrees of freedom
conceded_test$p.value      # P-value
conceded_test$conf.int     # Confidence interval
conceded_test$estimate     # Sample means

# Difference in average goals conceded

mean(barcelona_conceded) - mean(madrid_conceded)


# Significance level

alpha <- 0.05

# Hypothesis test decision

if (conceded_test$p.value < alpha) {
  print("Reject the null hypothesis.")
} else {
  print("Fail to reject the null hypothesis.")
}