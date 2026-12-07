df <- read.csv("data/social_media_vs_productivity.csv")
colnames(df)
ggplot(df, aes(x = daily_social_media_time)) +
  geom_histogram(bins = 30, fill = "skyblue", color = "white") +
  theme_minimal() +
  labs(title = "Distribution of Daily Social Media Time")
ggplot(df, aes(x = job_type, y = stress_level)) +
  geom_boxplot() +
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))

library(ggplot2)
library(dplyr)

# remove rows with missing gender or job_type if needed
df_plot <- df %>% filter(!is.na(gender), !is.na(job_type))

ggplot(df_plot, aes(x = job_type, fill = gender)) +
  geom_bar(position = "dodge") +
  theme_minimal(base_size = 12) +
  labs(
    title = "Number of Participants by Job Type and Gender",
    x = "Job type",
    y = "Count",
    fill = "Gender"
  ) +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))

ggplot(df, aes(x = job_type, y = sleep_hours, fill = gender)) +
  geom_boxplot(alpha = 0.7, outlier.alpha = 0.4) +
  theme_minimal(base_size = 12) +
  labs(
    title = "Sleep Hours by Gender",
    x = "Gender",
    y = "Sleep hours per night"
  ) +
  theme(legend.position = "none")


library(ggplot2)
# if you want element_markdown for strip labels, also:
# library(ggtext)

group_colors <- c(
  "Female" = "#ef798a", 
  "Male" = "#4b9ae9", 
  "Other" = "#ccf5ac"
)

df_sleep <- df |>
  dplyr::filter(!is.na(sleep_hours))

p_sleep_job_gender <- ggplot(df_sleep, aes(x = gender, y = sleep_hours, fill = gender)) +
  geom_boxplot(alpha = 0.7, outlier.alpha = 0.4,varwidth = TRUE,notch=TRUE,
               notchwidth = 0.8) +
  scale_y_continuous(limits = c(0, NA)) +
  scale_fill_manual(values = group_colors) +  
  coord_cartesian(clip = "off") +
  facet_grid(. ~ job_type) +   # one block per job type (horizontally)
  labs(
    title = "Sleep Hours by Gender Across Job Types",
    x = "Gender",
    y = "Sleep hours per night",
    fill = "Gender"
  ) +
  theme_minimal(base_size = 12) +
  theme(
    strip.text.x = element_text(size = 11, face = "bold"),         # facet labels
    panel.background = element_rect(fill = "white", colour = "grey60"),
    axis.text.x  = element_text(angle = 90, hjust = 1, face = "bold", size = 9),
    axis.text.y  = element_text(face = "bold", size = 9),
    plot.title   = element_text(size = 14, face = "bold", hjust = 0.5),
    panel.grid.major.y = element_line(color = "grey90", linetype = "dotted")
  )

p_sleep_job_gender
ggsave("figures/sleep_job_gender.pdf",plot = p_sleep_job_gender, width = 15,height = 5)




df_sleep <- df |>
  dplyr::filter(!is.na(stress_level))

p_sleep_job_gender <- ggplot(df_sleep, aes(x = gender, y = stress_level, fill = gender)) +
  geom_boxplot(alpha = 0.7, outlier.alpha = 0.4,varwidth = TRUE,notch=TRUE,
               notchwidth = 0.8) +
  scale_y_continuous(limits = c(0, NA)) +
  scale_fill_manual(values = group_colors) +  
  coord_cartesian(clip = "off") +
  facet_grid(. ~ job_type) +   # one block per job type (horizontally)
  labs(
    title = "Stress Level by Gender Across Job Types",
    x = "Gender",
    y = "Stress Level",
    fill = "Gender"
  ) +
  theme_minimal(base_size = 12) +
  theme(
    strip.text.x = element_text(size = 11, face = "bold"),         # facet labels
    panel.background = element_rect(fill = "white", colour = "grey60"),
    axis.text.x  = element_text(angle = 90, hjust = 1, face = "bold", size = 9),
    axis.text.y  = element_text(face = "bold", size = 9),
    plot.title   = element_text(size = 14, face = "bold", hjust = 0.5),
    panel.grid.major.y = element_line(color = "grey90", linetype = "dotted")
  )

p_sleep_job_gender

ggsave("figures/stress_job_gender.pdf",plot = p_sleep_job_gender, width = 15,height = 5)



df_sleep <- df |>
  dplyr::filter(!is.na(daily_social_media_time))

p_sleep_job_gender <- ggplot(df_sleep, aes(x = gender, y = daily_social_media_time, fill = gender)) +
  geom_boxplot(alpha = 0.7, outlier.alpha = 0.4,varwidth = TRUE,notch=TRUE,
               notchwidth = 0.8) +
  scale_y_continuous(limits = c(0, NA)) +
  scale_fill_manual(values = group_colors) +  
  coord_cartesian(clip = "off") +
  facet_grid(. ~ job_type) +   # one block per job type (horizontally)
  labs(
    title = "Daily Social Media Time by Gender Across Job Types",
    x = "Gender",
    y = "Daily Social Media Time",
    fill = "Gender"
  ) +
  theme_minimal(base_size = 12) +
  theme(
    strip.text.x = element_text(size = 11, face = "bold"),         # facet labels
    panel.background = element_rect(fill = "white", colour = "grey60"),
    axis.text.x  = element_text(angle = 90, hjust = 1, face = "bold", size = 9),
    axis.text.y  = element_text(face = "bold", size = 9),
    plot.title   = element_text(size = 14, face = "bold", hjust = 0.5),
    panel.grid.major.y = element_line(color = "grey90", linetype = "dotted")
  )

p_sleep_job_gender
ggsave("figures/daily_social_media_time_job_gender.pdf",plot = p_sleep_job_gender, width = 15,height = 5)




df_sleep <- df |>
  dplyr::filter(!is.na(job_satisfaction_score))

p_sleep_job_gender <- ggplot(df_sleep, aes(x = gender, y = job_satisfaction_score, fill = gender)) +
  geom_boxplot(alpha = 0.7, outlier.alpha = 0.4,varwidth = TRUE,notch=TRUE,
               notchwidth = 0.8) +
  scale_y_continuous(limits = c(0, NA)) +
  scale_fill_manual(values = group_colors) +  
  coord_cartesian(clip = "off") +
  facet_grid(. ~ job_type) +   # one block per job type (horizontally)
  labs(
    title = "Job Satisfaction Score by Gender Across Job Types",
    x = "Gender",
    y = "Job Satisfaction Score",
    fill = "Gender"
  ) +
  theme_minimal(base_size = 12) +
  theme(
    strip.text.x = element_text(size = 11, face = "bold"),         # facet labels
    panel.background = element_rect(fill = "white", colour = "grey60"),
    axis.text.x  = element_text(angle = 90, hjust = 1, face = "bold", size = 9),
    axis.text.y  = element_text(face = "bold", size = 9),
    plot.title   = element_text(size = 14, face = "bold", hjust = 0.5),
    panel.grid.major.y = element_line(color = "grey90", linetype = "dotted")
  )

p_sleep_job_gender
ggsave("figures/job_satisfaction_score_job_gender.pdf",plot = p_sleep_job_gender, width = 15,height = 5)


df_sleep <- df |>
  dplyr::filter(!is.na(job_satisfaction_score))

p_sleep_job_gender <- ggplot(df_sleep, aes(x = gender, y = job_satisfaction_score, fill = gender)) +
  geom_boxplot(alpha = 0.7, outlier.alpha = 0.4,varwidth = TRUE,notch=TRUE,
               notchwidth = 0.8) +
  scale_y_continuous(limits = c(0, NA)) +
  scale_fill_manual(values = group_colors) +  
  coord_cartesian(clip = "off") +
  facet_grid(. ~ job_type) +   # one block per job type (horizontally)
  labs(
    title = "Job Satisfaction Score by Gender Across Job Types",
    x = "Gender",
    y = "Job Satisfaction Score",
    fill = "Gender"
  ) +
  theme_minimal(base_size = 12) +
  theme(
    strip.text.x = element_text(size = 11, face = "bold"),         # facet labels
    panel.background = element_rect(fill = "white", colour = "grey60"),
    axis.text.x  = element_text(angle = 90, hjust = 1, face = "bold", size = 9),
    axis.text.y  = element_text(face = "bold", size = 9),
    plot.title   = element_text(size = 14, face = "bold", hjust = 0.5),
    panel.grid.major.y = element_line(color = "grey90", linetype = "dotted")
  )

p_sleep_job_gender
ggsave("figures/job_satisfaction_score_job_gender.pdf",plot = p_sleep_job_gender, width = 15,height = 5)


df_sleep <- df |>
  dplyr::filter(!is.na(days_feeling_burnout_per_month))

p_sleep_job_gender <- ggplot(df_sleep, aes(x = gender, y = days_feeling_burnout_per_month, fill = gender)) +
  geom_boxplot(alpha = 0.7, outlier.alpha = 0.4,varwidth = TRUE,notch=TRUE,
               notchwidth = 0.8) +
  scale_y_continuous(limits = c(0, NA)) +
  scale_fill_manual(values = group_colors) +  
  coord_cartesian(clip = "off") +
  facet_grid(. ~ job_type) +   # one block per job type (horizontally)
  labs(
    title = "Job Satisfaction Score by Gender Across Job Types",
    x = "Gender",
    y = "Job Satisfaction Score",
    fill = "Gender"
  ) +
  theme_minimal(base_size = 12) +
  theme(
    strip.text.x = element_text(size = 11, face = "bold"),         # facet labels
    panel.background = element_rect(fill = "white", colour = "grey60"),
    axis.text.x  = element_text(angle = 90, hjust = 1, face = "bold", size = 9),
    axis.text.y  = element_text(face = "bold", size = 9),
    plot.title   = element_text(size = 14, face = "bold", hjust = 0.5),
    panel.grid.major.y = element_line(color = "grey90", linetype = "dotted")
  )

p_sleep_job_gender
#ggsave("figures/job_satisfaction_score_job_gender.pdf",plot = p_sleep_job_gender, width = 15,height = 5)



model <- lm(
  actual_productivity_score ~ 
    age + gender + job_type +
    daily_social_media_time + number_of_notifications +
    stress_level + sleep_hours + screen_time_before_sleep +
    days_feeling_burnout_per_month + weekly_offline_hours +
    job_satisfaction_score + breaks_during_work +
    uses_focus_apps + has_digital_wellbeing_enabled +
    coffee_consumption_per_day + work_hours_per_day,
  data = df
)

summary(model)


ggplot(df, aes(x = job_type, fill = gender)) +
  geom_bar(position = "dodge") +
  theme_minimal() +
  labs(title = "Gender distribution across job types",
       y = "Count")


colnames(df)


df %>%
  group_by(gender) %>%
  summarise(
    n        = n(),
    mean_age = mean(age, na.rm = TRUE),
    sd_age   = sd(age, na.rm = TRUE),
    median   = median(age, na.rm = TRUE),
    min_age  = min(age, na.rm = TRUE),
    max_age  = max(age, na.rm = TRUE)
  )




