# install packages
install.packages(c("dplyr", "tidyr", "ggplot2"))

# load libraries
library(dplyr)
library(tidyr)
library(ggplot2)

# Main research question: Differences between men & women basketball athletes?
# - Does higher match ct, train intsity & hrs per wk make injury indicator higher? COMPLETE
# - Does higher match ct, train intnsity & hrs per week make fatigue higher? 
# - Does higher match ct, train intnsity & hrs per week impact player performance & team contrib?
# - Does higher train intsity, hrs per week, & limited recovery decrease load balance, when compared to higher recovery time?

# dataframe
injury = read.csv("collegiate_athlete_injury_dataset.csv")

# exploratory introduction analysis
summary(injury)
head(injury)

# Demographic Analysis
injury %>%
  count(Gender, Position) %>%
  group_by(Gender) %>%
  mutate(percentage = (n / sum(n)) * 100)

ggplot(injury, aes(x = Position, fill = Gender)) +
  geom_bar(position = "dodge") +
  labs(
    title = "Number of Athletes by Position and Gender",
    y = "Number of Athletes",
    x = "Position"
  )

injury %>%
  group_by(Gender) %>%
  summarise(
    Avg_Age = mean(Age),
    Avg_Height = mean(Height_cm),
    Avg_Weight = mean(Weight_kg)
  )

# Does higher match ct, train intsity & hrs per wk make injury indicator higher?
# Relevant Variables: Gender, Match_, Training_Hours, Injury Ind, ACL_Risk
injury %>%
  group_by(Gender) %>%
  summarise(
    mean(Match_Count_Per_Week),
    median(Match_Count_Per_Week),
    sd(Match_Count_Per_Week),
    n = n(),
    percentage = (n()/300) * 100
  )

# Average Intensity & Training Hrs
injury %>%
  group_by(Gender) %>%
  summarise(
    Avg_Intensity = mean(Training_Intensity),
    Avg_Training_Hrs = mean(Training_Hours_Per_Week)
  )

# Average Matches Played
injury %>%
  group_by(Gender) %>%
  summarise(Avg_Matches = mean(Match_Count_Per_Week))

# Average Rest
injury %>%
  group_by(Gender) %>%
  summarise(
    Avg_Recovery_Days = mean(Recovery_Days_Per_Week),
    Avg_Rest = mean(Rest_Between_Events_Days)
  )

# Comparing Scores by Gender
injury %>%
  group_by(Gender) %>%
  summarise(
    Avg_Fatigue = mean(Fatigue_Score),
    Avg_Performance = mean(Performance_Score),
    Avg_Team_Contribution = mean(Team_Contribution_Score),
    Avg_Load_Balance = mean(Load_Balance_Score),
    Avg_ACL_Risk = mean(ACL_Risk_Score)
  )

# Injury Indicator
injury %>%
  group_by(Gender) %>%
  summarise(
    Injury_Rate = mean(Injury_Indicator) * 100
  )

# Proportion of Injury frequency in both genders Visualization
ggplot(injury, aes(x = Gender, fill = as.factor(Injury_Indicator))) +
  geom_bar(position = "fill") +
  labs(y = "Proportion", fill = "Injury") +
  theme_bw()

# Does higher match ct, train intsity & hrs per wk make injury indicator higher?
injury_model <- glm(
  Injury_Indicator ~ Match_Count_Per_Week +
    Training_Intensity +
    Training_Hours_Per_Week,
  data = injury,
  family = "binomial"
)

summary(injury_model)

# Does higher match ct, train intnsity & hrs per week make fatigue higher?
vars <- injury %>%
  select(Match_Count_Per_Week,
         Training_Intensity,
         Training_Hours_Per_Week,
         Fatigue_Score)

cor(vars, use = "complete.obs")

fatigue_model <- lm(
  Fatigue_Score ~ Match_Count_Per_Week +
    Training_Intensity +
    Training_Hours_Per_Week,
  data = injury
)

summary(fatigue_model)

# Training Hrs & Fatigue Score Visualization
ggplot(injury, aes(x = Training_Hours_Per_Week, y = Fatigue_Score)) +
  geom_point(alpha = .6) +
  geom_smooth(method = "lm") +
  theme_bw()

# Does higher match ct, train intnsity & hrs per week impact player performance & team contrib?
performance_model <- lm(
  Performance_Score ~ Match_Count_Per_Week +
    Training_Intensity +
    Training_Hours_Per_Week,
  data = injury
)

summary(performance_model)

team_model <- lm(
  Team_Contribution_Score ~ Match_Count_Per_Week +
    Training_Intensity +
    Training_Hours_Per_Week,
  data = injury
)

summary(team_model)

# Training Hrs & Performance Score Compared by Gender Visualization
ggplot(injury, aes(x = Training_Hours_Per_Week, y = Performance_Score, color = Gender)) +
  geom_point(alpha = 0.6) +
  geom_smooth(method = "lm", se = FALSE) +
  theme_bw() +
  labs(
    title = "Training Hours per Week vs Performance Score",
    x = "Training Hours per Week",
    y = "Performance Score"
  )

# Training Intensity & Performance Score Visualization
ggplot(injury, aes(x = Training_Intensity, y = Performance_Score)) +
  geom_point(alpha = 0.6) +
  geom_smooth(method = "lm") +
  theme_bw() +
  labs(
    title = "Training Intensity vs Performance Score",
    x = "Training Intensity",
    y = "Performance Score"
  )

# Training Hrs & Team Contribution Visualization
ggplot(injury, aes(x = Training_Hours_Per_Week, y = Team_Contribution_Score)) +
  geom_point(alpha = 0.6) +
  geom_smooth(method = "lm") +
  theme_bw() +
  labs(
    title = "Training Hours per Week vs Team Contribution",
    x = "Training Hours per Week",
    y = "Team Contribution Score"
  )

# Match Count & Team Contribution Visualization
ggplot(injury, aes(x = Match_Count_Per_Week, y = Team_Contribution_Score)) +
  geom_jitter(width = 0.1, alpha = 0.6) +
  geom_smooth(method = "lm") +
  theme_bw() +
  labs(
    title = "Match Count per Week vs Team Contribution",
    x = "Matches per Week",
    y = "Team Contribution Score"
  )


# Does higher train intsity, hrs per week, & limited recovery decrease load balance
vars_lb <- injury %>%
  select(Training_Intensity,
         Training_Hours_Per_Week,
         Recovery_Days_Per_Week,
         Load_Balance_Score)

cor(vars_lb, use = "complete.obs")

load_balance_model <- lm(
  Load_Balance_Score ~ Training_Intensity +
    Training_Hours_Per_Week +
    Recovery_Days_Per_Week,
  data = injury
)

summary(load_balance_model)

# Recovery Days & Load Balance Visualization
ggplot(injury, aes(x = Recovery_Days_Per_Week, y = Load_Balance_Score)) +
  geom_point(alpha = 0.6) +
  geom_smooth(method = "lm") +
  theme_bw() +
  labs(
    title = "Recovery Days per Week vs Load Balance Score",
    x = "Recovery Days per Week",
    y = "Load Balance Score"
  )

# Training Hours & Load Balance Visualization
ggplot(injury, aes(x = Training_Hours_Per_Week, y = Load_Balance_Score)) +
  geom_point(alpha = 0.6) +
  geom_smooth(method = "lm") +
  theme_bw() +
  labs(
    title = "Training Hours per Week vs Load Balance Score",
    x = "Training Hours per Week",
    y = "Load Balance Score"
  )

# Recovery & Training Load Visualization
injury <- injury %>%
  mutate(Training_Load = Training_Intensity * Training_Hours_Per_Week)

ggplot(injury, aes(x = Training_Load, y = Load_Balance_Score)) +
  geom_point(alpha = 0.6, color = "steelblue") +
  geom_smooth(method = "lm", se = FALSE, color = "black") +
  facet_wrap(~ Recovery_Days_Per_Week) +
  scale_y_continuous(limits = c(60, 100)) +
  theme_bw() +
  labs(
    title = "Training Load vs Load Balance by Recovery Days",
    x = "Training Load",
    y = "Load Balance Score"
  )

