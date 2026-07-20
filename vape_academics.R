#################################################
# ILE: ADOLESCENT VAPING AND ACADEMIC PERFORMANCE
#################################################

# load packages
if (!require("pacman")) install.packages("pacman")
p_load(tidyverse, rio, here, summarytools, janitor, dplyr, tidyverse, gtsummary, 
       gt, tableone, cardx, skimr, ggplot2, ggdag, parameters, survey, gt, rlang) 

# --------------------------------------
# data cleaning
# --------------------------------------

# import data
yrbs_raw <- rio::import(here("r", "ile", "data", "xxhq.xlsx")) %>%
  clean_names()

# apply exclusions
yrbs <- yrbs_raw %>%
  # select variables of interest
  select("q35", "q36", "q87", "q1", "q2", "raceeth", "q26", 
         "q84", "q19", "q23", "q24", "q25", "psu", "stratum", "weight")

skimr::skim(yrbs) # check

# creating variables for analysis
yrbs <- yrbs %>%
  rowwise() %>%
  mutate(
    # vaping indicator based on q35 and q36
    vape = case_when(
      q35 == 2 | (q35 == 1 & q36 == 1)        ~ 0,  # no vape
      q35 == 1 & q36 %in% c(2, 3, 4, 5, 6, 7) ~ 1,  # vape
      TRUE ~ NA_real_
    ),
    # academic indicator based on q87
    grade = case_when(
      q87 %in% c(1, 2)    ~ 0,  # good performance 
      q87 %in% c(3, 4, 5) ~ 1,  # poor performance
      TRUE ~ NA_real_
    ),
    # age based on q1
    age = case_when(
      q1 %in% c(1, 2) ~ 1, # 13 years or younger
      q1 == 3 ~ 2,         # 14 years
      q1 == 4 ~ 3,         # 15 years
      q1 == 5 ~ 4,         # 16 years
      q1 == 6 ~ 5,         # 17 years
      q1 == 7 ~ 6,         # 18 years or older
      TRUE ~ NA_real_
    ),
    # race and ethnicity based on raceeth
    race = case_when(
      raceeth == 5 ~ 1,  # non-hispanic white
      raceeth == 3 ~ 2,  # non-hispanic black
      raceeth == 6 ~ 3,  # hispanic/latino
      raceeth == 2 ~ 4,  # asian
      TRUE ~ NA_real_
    ),
    # mental health status based on q28 and q84
    mental = case_when(
      q26 == 2 | q84 %in% c(1, 2, 3) ~ 0,  # good mental health
      q26 == 1 | q84 %in% c(4, 5)    ~ 1,  # poor mental health
      TRUE ~ NA_real_ 
    ),
    # adverse childhood experiences based on q19 and q23-25
    ace = case_when(
      q19 == 2 & q23 %in% c(1, 2) & q24 == 2 & q25 == 2    ~ 0, # no ace
      q19 == 1 | q23 %in% c(3, 4, 5) | q24 == 1 | q25 == 1 ~ 1, # ace
      TRUE ~ NA_real_
    )
  ) %>%
  ungroup()

skimr::skim(yrbs)

# flag missing
#yrbs_na <- yrbs %>%
#  mutate(
#    vape_na   = if_else(is.na(vape), 1, 0),
#    grade_na  = if_else(is.na(grade), 1, 0),
#    race_na   = if_else(is.na(race), 1, 0),
#    age_na    = if_else(is.na(age), 1, 0),
#    sex_na    = if_else(is.na(q2), 1, 0),
#    mental_na = if_else(is.na(mental), 1, 0),
#    ace_na    = if_else(is.na(ace), 1, 0)
#  )
# remove missing
#yrbs_na <- filter(
#  vape_na == 0, 
#  grade_na == 0, 
#  race_na == 0,
#  age_na == 0,
#  sex_na == 0,
#  mental_na == 0,
#  ace_na == 0)

# creating factors for categorical variables
yrbs_23 <- yrbs %>%
  select("vape", "grade", "race", "age", "q2", "mental", "ace", "psu", "stratum", "weight") %>%
  mutate(
    vape = factor(vape, levels = c(0, 1), labels = c("No Vape", "Vape")),
    grade = factor(grade, levels = c(0, 1), labels = c("Good Performance", "Poor Performance")),
    race = factor(race, levels = c(1, 2, 3, 4), labels = c("NHW", "NHB", "Hispanic/Latino", "Asian")),
    age = factor(age, levels = c(1, 2, 3, 4, 5, 6), 
                 labels = c("13 Years or Younger", "14 Years", "15 Years", "16 Years", 
                            "17 Years", "18 Years or Older")),
    sex = factor(q2, levels = c(1, 2), labels = c("Female", "Male")),
    mental = factor(mental, levels = c(0, 1), labels = c("Good Mental Health", "Poor Mental Health")),
    ace = factor(ace, levels = c(0, 1), labels = c("No ACE", "ACE"))
  )

skimr::skim(yrbs_23)  # check

# create survey design object
design <- svydesign(
  id = ~psu,
  strata = ~stratum,
  weights = ~weight,
  data = yrbs_23, nest = TRUE
)

# create subset for analysis
yrbs_sub <- subset(
  design,
  !is.na(vape) & !is.na(grade) &
  !is.na(age) & !is.na(race) &
  !is.na(sex) & !is.na(mental) & !is.na(ace)
  )

# --------------------------------------
# descriptive stats
# --------------------------------------

# dag using ggdag and ggplot
dag <- dagify(
  grade ~ vape + age + sex + race + mental + ace,
  vape ~ age + sex + race + mental + ace,
  labels = c(
    grade = "Academic Performance",
    vape = "Vaping",
    age = "Age",
    sex = "Sex",
    race = "Race/Ethnicity",
    mental = "Mental Health Status",
    ace = "ACE"),
  coords = list(
    x = c(vape = 0, age = 1.5, sex = 1.5, ace = 1.5, mental = 1.5, race = 1.5, grade = 3),
    y = c(vape = 0, age = 1.25, sex = .75, ace = -.75, mental = -1.5, race = 1.75, grade = 0)
  )
)

ggdag(dag) + 
  geom_dag_edges() +
  geom_dag_point() +
  geom_dag_label(aes(label = label), size = 4) +
  theme_dag_blank()

# table 1 using gtsummary and tableone
#unweighted
yrbs_23 %>%
  tbl_summary(
    by = "vape",
    missing = "no"
  ) %>%
  add_overall() %>%  # obtain overall estimates
  add_p() %>%
  as_gt() %>%
  gtsave(filename = "C:/Users/kaela/OneDrive/Documentos/r/ile/results/table1.html")

#weighted
yrbs_sub %>%
  tbl_svysummary(
    by = vape,
    include = c(grade, race, age, sex, mental, ace),
    missing = "no"
  ) %>%
  add_overall() %>%
  add_p() %>%
  as_gt() %>%
  gtsave(filename = "C:/Users/kaela/OneDrive/Documentos/r/ile/results/table1_weight.html")

tb1 <- print(
  tableone::svyCreateTableOne(
    data = yrbs_sub,
    vars = c("grade", "race", "age", "sex", "mental", "ace"),
    strata = "vape"),
  contDigits = 3, varLabels = TRUE, showAllLevels = TRUE, includeNA = FALSE
) %>%
  data.frame()

write.csv(tb1, file = "C:/Users/kaela/OneDrive/Documentos/r/ile/results/table1_weight.csv", na = "")

# --------------------------------------
# logistic regression
# --------------------------------------

# logistic regression: crude
vape_grade_c <- svyglm(
  grade ~ vape, 
  design = design, 
  family = binomial, data = yrbs_sub)

model_parameters(vape_grade_c, exponentiate = TRUE, ci_method = "wald", digits = 2) # crude OR

# logistic regression: adjusted
vape_grade_a <- svyglm(
  grade ~ vape + age + race + q2 + mental + ace, 
  design = design, 
  family = binomial, data = yrbs_sub)

model_parameters(vape_grade_a, exponentiate = TRUE, ci_method = "wald", digits = 2) # adjusted OR


















