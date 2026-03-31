### Neil Miller
### neilsmiller95@gmail.com
### Last updated: March 31, 2026

library(readr)
library(dplyr)
library(stringr)
library(tidyverse)
library(ggplot2)

# Downloaded from https://cthrupayroll.mass.gov/#!/view-data on March 26, 2026
Commonwealth_Of_Massachusetts_Payrollv3 <- read_csv("C:/Users/JerryKatz/Downloads/Commonwealth_Of_Massachusetts_Payrollv3.csv")

# --- Civil Engineers ---
civil_engineers <- Commonwealth_Of_Massachusetts_Payrollv3 %>%
  filter(between(YEAR, 2011, 2025)) %>%
  filter(DEPARTMENT_DIVISION == "MASSACHUSETTS DEPARTMENT OF TRANSPORTATION (DOT)") %>%
  filter(POSITION_TYPE == "Full Time Employee") %>%
  filter(str_detect(POSITION_TITLE, "Civil Engineer")) %>%
  group_by(YEAR) %>%
  summarize(n = n_distinct(TRANS_NO)) %>%
  arrange(YEAR) %>%
  mutate(Group = "Civil Engineers")

# --- Other Project Employees ---
other_employees <- Commonwealth_Of_Massachusetts_Payrollv3 %>%
  filter(between(YEAR, 2011, 2025)) %>%
  filter(DEPARTMENT_DIVISION == "MASSACHUSETTS DEPARTMENT OF TRANSPORTATION (DOT)") %>%
  filter(POSITION_TYPE == "Full Time Employee") %>%
  filter(str_detect(POSITION_TITLE, "Program Coordinator|Engineering Aide|Transportation Prg Planner|Program Manager")) %>%
  group_by(YEAR) %>%
  summarize(n = n_distinct(TRANS_NO)) %>%
  arrange(YEAR) %>%
  mutate(Group = "Other Project Employees")

# --- Combine ---
combined <- bind_rows(civil_engineers, other_employees)

# --- Plot ---
ggplot(combined, aes(x = YEAR, y = n, color = Group, group = Group)) +
  geom_line(linewidth = 1.2) +
  geom_point(size = 2.5) +
  scale_color_manual(
    values = c("Civil Engineers" = "#1f77b4", "Other Project Employees" = "#ff7f0e")
  ) +
  scale_x_continuous(breaks = 2011:2025) +
  labs(
    title = "Full-Time Transportation Planning Employees at MassDOT (2011–2025)",
    subtitle = "Civil Engineers and Other Project Employees",
    x = "Year",
    y = "Number of Employees",
    color = NULL,
    caption = '"Other Project Employees" includes employees with the following position titles:\nProgram Coordinator, Engineering Aide, Transportation Program Planner, Program Manager.\nData source: CTHRU - Statewide Payroll, https://cthrupayroll.mass.gov/#!/view-data'
  ) +
  theme_minimal(base_size = 13) +
  theme(
    plot.title = element_text(face = "bold"),
    legend.position = "bottom",
    panel.grid.minor = element_blank()
  )


civil_engineer_iv_v_vi <- Commonwealth_Of_Massachusetts_Payrollv3 %>%
  filter(between(YEAR, 2011, 2025)) %>%
  filter(DEPARTMENT_DIVISION == "MASSACHUSETTS DEPARTMENT OF TRANSPORTATION (DOT)") %>%
  filter(POSITION_TYPE == "Full Time Employee") %>%
  filter(str_detect(POSITION_TITLE, "Civil Engineer IV|Civil Engineer V|Civil Engineer VI")) %>%
  mutate(POSITION_TITLE = str_to_upper(POSITION_TITLE)) %>%   # Some positions coded "Civil Engineer vi"
  group_by(YEAR, POSITION_TITLE) %>%
  summarize(n = n_distinct(TRANS_NO),
            min_salary = min(ANNUAL_RATE[ANNUAL_RATE != 0], na.rm = TRUE),
            max_salary = max(ANNUAL_RATE)) %>%
  arrange(YEAR) %>%
  mutate(POSITION_TITLE = recode(POSITION_TITLE,
                                 "CIVIL ENGINEER IV" = "Civil Engineer IV",
                                 "CIVIL ENGINEER V"  = "Civil Engineer V",
                                 "CIVIL ENGINEER VI" = "Civil Engineer VI"))

ggplot(civil_engineer_iv_v_vi, aes(x = YEAR, y = n, color = POSITION_TITLE, group = POSITION_TITLE)) +
  geom_line(linewidth = 1.2) +
  geom_point(size = 2.5) +
  scale_color_manual(
    values = c(
      "Civil Engineer IV" = "#2196F3",
      "Civil Engineer V"  = "#FF9800",
      "Civil Engineer VI" = "#4CAF50"
    )
  ) +
  scale_x_continuous(breaks = 2011:2025) +
  labs(
    title = "Senior Civil Engineers at MassDOT Over Time",
    subtitle = "Full-Time Employees, Grades IV–VI (2011–2025)",
    x = "Year",
    y = "Number of Employees",
    color = NULL,
    caption = 'Full-time employees.\nData source: CTHRU - Statewide Payroll, https://cthrupayroll.mass.gov/#!/view-data'
  ) +
  theme_minimal(base_size = 13) +
  theme(
    plot.title    = element_text(face = "bold"),
    axis.text.x   = element_text(angle = 45, hjust = 1),
    legend.position = "bottom",
    panel.grid.minor = element_blank()
  )
