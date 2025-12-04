---
title: "analysis_code.R"
author: "steven sebide"
date: "`r Sys.Date()`"
output: html_document
---

```{r setup, include=FALSE}
knitr::opts_chunk$set(echo = TRUE)
```

---
title: "FINAL PROJECT GDM"
author: "steven sebide"
date: "`r Sys.Date()`"
output:
  html_document: default
  word_document: default
---

```{r setup, include=FALSE}
knitr::opts_chunk$set(echo = TRUE)
```


```{r}

library(tidyverse)  # For data manipulation
library(lmtest)        # For logistic regression
library(broom)      # For tidying model outputs
library(car)        # For multicollinearity check
library(pscl)      # For pseudo R-squared
library(haven) 
library(table1)
library(sjlabelled)
library(janitor)
library(tableone)
library(dplyr) 


```

```{r}
# Install if needed
packages <- c("survey","mediation", "DiagrammeR", "readr", "rsvg")
lapply(packages, require, character.only = TRUE)

```


#import data
```{r}
brfss2022 <- read_xpt("LLCP2023.XPT")
```


#Keep only women aged 40–64
```{r}
df <- brfss2022 %>%
  filter(
    `_SEX` == 2,                      # 2 = Female
    `_AGEG5YR` %in% c(5, 6, 7, 8, 9)   # Age 40–65
  )

```

#Creting a new dataset with variables to use
```{r}
DATA <- df %>% dplyr::select(`_SEX`, `_AGEG5YR`, `_RACE`, `DIABETE4`, `CVDSTRK3`, `CVDINFR4`, `CVDCRHD4`, `BPHIGH6`, `CHOLMED3`, `EDUCA`, `INCOME3`, `_BMI5CAT`, `SMOKE100`, `EXERANY2`, `DRNKANY6`, `_HLTHPL1`, `MARITAL`)

```



```{r}
write.csv(DATA, "brfss1_2023.csv", row.names = FALSE)

```



#Recode sex as a factor
```{r}
DATA$`_SEX` <- factor(ifelse(DATA$`_SEX` == 2, "Female", NA))

```

#Recoding age variable
```{r}
DATA$`_AGEG5YR` <- dplyr::recode(DATA$`_AGEG5YR`,
                              `5` = "40–44",
                              `6` = "45–49",
                              `7` = "50–54",
                              `8` = "55–59",
                              `9` = "60–64")
# Convert to factor
DATA$`_AGEG5YR` <- factor(DATA$`_AGEG5YR`, levels = c("40–44", "45–49", "50–54", "55–59", "60–64"))

```

# Recode _RACE into four categories
```{r}
DATA$`_RACE` <- with(DATA, ifelse(is.na(`_RACE`), NA,
                              ifelse(`_RACE` == 1, "White",
                              ifelse(`_RACE` == 2, "Black",
                              ifelse(`_RACE` == 8, "Hispanic", "Other")))))

# Convert to factor
DATA$`_RACE` <- factor(DATA$`_RACE`, levels = c("White", "Black", "Hispanic", "Other"))

```

#Recoding education variable
```{r}
DATA$EDUCA <- dplyr::case_when(
  DATA$EDUCA %in% c(1, 2, 3) ~ "Less than high school",
  DATA$EDUCA == 4 ~ "High school graduate",
  DATA$EDUCA == 5 ~ "Some college",
  DATA$EDUCA == 6 ~ "College graduate",
  DATA$EDUCA %in% c(9, NA) ~ NA_character_  # handle refused/missing
)
DATA$EDUCA <- factor(DATA$EDUCA,
  levels = c("Less than high school", "High school graduate", "Some college", "College graduate")
)

```

#Recoding income variable
```{r}
DATA$INCOME3 <- dplyr::case_when(
  DATA$INCOME3 %in% c(1,2,3) ~ "Low income",
  DATA$INCOME3 %in% c(4,5,6,7) ~ "Middle income",
  DATA$INCOME3 %in% c(8,9,10,11) ~ "High income",
  DATA$INCOME3 %in% c(77,99, NA) ~ NA_character_
)

DATA$INCOME3 <- factor(
  DATA$INCOME3,
  levels = c("Low income", "Middle income", "High income")
)

```


# Create GDM exposure variable
```{r}
DATA <- DATA %>%
  mutate(
    GDM = case_when(
      DIABETE4 == 2 ~ "History of GDM",          # Yes, only during pregnancy
      DIABETE4 %in% c(1, 3, 4) ~ "No history of GDM",  # All others
      DIABETE4 %in% c(7, 9) ~ NA_character_,     # DK / Refused
      TRUE ~ NA_character_                      # Missing
    ),
    GDM = factor(GDM,
                         levels = c("No history of GDM", "History of GDM"))
  )

```

#Data management
```{r}
DATA$`_BMI5CAT` <- factor(
  DATA$`_BMI5CAT`,
  levels = c(1, 2, 3, 4),
  labels = c("Underweight", "Normal weight", "Overweight", "Obese")
)

# Recode SMOKE100
DATA$SMOKE100 <- dplyr::case_when(DATA$SMOKE100 == 1 ~ "Yes",
DATA$SMOKE100 == 2 ~ "No", DATA$SMOKE100 %in% c(7, 9, NA) ~ NA_character_  # handle Don't know, Refused, Missing
)

# Convert to factor
DATA$SMOKE100 <- factor(DATA$SMOKE100, levels = c("Yes", "No")
                    
)

# Recode EXERANY2
DATA$EXERANY2 <- dplyr::case_when(DATA$EXERANY2 == 1 ~ "Yes",
DATA$EXERANY2 == 2 ~ "No", DATA$EXERANY2 %in% c(7, 9, NA) ~ NA_character_  # handle Don't know, Refused, Missing
)

# Convert to factor
DATA$EXERANY2 <- factor(DATA$EXERANY2, levels = c("Yes", "No")
)
# Recode DRNKANY6
DATA$DRNKANY6 <- dplyr::case_when(DATA$DRNKANY6 == 1 ~ "Yes",
DATA$DRNKANY6 == 2 ~ "No", DATA$DRNKANY6 %in% c(7, 9, NA) ~ NA_character_  # handle Don't know, Refused, Missing
)

# Convert to factor
DATA$DRNKANY6 <- factor(DATA$DRNKANY6, levels = c("Yes", "No")
)
# Recode _HLTHPL1
DATA$`_HLTHPL1` <- dplyr::case_when(DATA$`_HLTHPL1` == 1 ~ "Have some form of insurance", DATA$`_HLTHPL1` == 2 ~ "Do not have insurance",DATA$`_HLTHPL1` %in% c(9, NA) ~ NA_character_  # handle Don't know, Refused, Missing
)

# Convert to factor
DATA$`_HLTHPL1` <- factor(DATA$`_HLTHPL1`, levels = c("Have some form of insurance", "Do not have insurance")
)

# Recode MARITAL into 3 collapsed categories
DATA$MARITAL <- dplyr::case_when(DATA$MARITAL == 1 ~ "Married",
DATA$MARITAL %in% c(5, 6) ~ "Never married", DATA$MARITAL %in% c(2, 3, 4) ~ "Previously married",
  TRUE ~ NA_character_
)

# Convert to factor with proper order
DATA$MARITAL <- factor(DATA$MARITAL, levels = c("Married", "Never married", "Previously married")
)
# Recode CVDSTRK3
DATA$CVDSTRK3 <- dplyr::case_when(DATA$CVDSTRK3 == 1 ~ "Yes",
  DATA$CVDSTRK3 == 2 ~ "No", DATA$CVDSTRK3 %in% c(7, 9, NA) ~ NA_character_  # handle Don't know, Refused, Missing
)

# Convert to factor
DATA$CVDSTRK3 <- factor(DATA$CVDSTRK3, levels = c("Yes", "No")
)

# Recode CVDINFR4
DATA$CVDINFR4 <- dplyr::case_when(DATA$CVDINFR4 == 1 ~ "Yes",
DATA$CVDINFR4 == 2 ~ "No", DATA$CVDINFR4 %in% c(7, 9, NA) ~ NA_character_  # handle Don't know, Refused, Missing
)

# Convert to factor
DATA$CVDINFR4 <- factor(DATA$CVDINFR4, levels = c("Yes", "No")
)

# Recode CVDCRHD4
DATA$CVDCRHD4 <- dplyr::case_when(DATA$CVDCRHD4 == 1 ~ "Yes",
DATA$CVDCRHD4 == 2 ~ "No", DATA$CVDCRHD4 %in% c(7, 9, NA) ~ NA_character_  # handle Don't know, Refused, Missing
)

# Convert to factor
DATA$CVDCRHD4 <- factor(DATA$CVDCRHD4, levels = c("Yes", "No")
)

DATA <- DATA %>%
  mutate(BPHIGH6 = case_when(BPHIGH6 == 1 ~ "Hypertensive", BPHIGH6 == 2 ~ "Hypertensive during pregnancy", BPHIGH6 == 4 ~ "Elevated blood pressure", BPHIGH6 == 3 ~ "Normal", BPHIGH6 %in% c(7, 9) ~ NA_character_,
      TRUE ~ NA_character_
    ),
    BPHIGH6 = factor(BPHIGH6,
                       levels = c("Normal", "Elevated blood pressure", 
                                  "Hypertensive", "Hypertensive during pregnancy"))
  )

# Recode CHOLMED3
DATA$CHOLMED3 <- dplyr::case_when(DATA$CHOLMED3 == 1 ~ "Yes",
DATA$CHOLMED3 == 2 ~ "No", DATA$CHOLMED3 %in% c(7, 9, NA) ~ NA_character_  # handle Don't know, Refused, Missing
)

# Convert to factor
DATA$CHOLMED3 <- factor(DATA$CHOLMED3, levels = c("Yes", "No")
)

```


#Create the binary composite CVD variable
```{r}
DATA <- DATA %>%
  mutate(
    CVD = case_when(
      CVDSTRK3 == "Yes" ~ 1,
      CVDINFR4 == "Yes" ~ 1,
      CVDCRHD4 == "Yes" ~ 1,
      BPHIGH6 %in% c("Hypertensive", "Hypertensive during pregnancy", "Elevated blood pressure") ~ 1,

      # If all are normal/no
      CVDSTRK3 == "No" &
        CVDINFR4 == "No" &
        CVDCRHD4 == "No" &
        BPHIGH6 == "Normal" ~ 0,

      TRUE ~ NA_real_
    )
  )%>%
  mutate(
    CVD = factor(CVD,
                 levels = c(0,1),
                 labels = c("No", "Yes"))
  )

```



# Rename columns
```{r}

names(DATA)[c(1:19)] <- c("Sex", "Age", "Race", "Diabetes", "Stroke", "Heart Attack", "Coronary Heart Disease", "BP", "Cholesterol Medication Use", "Education", "Income", "BMI", "Ever Smoked", "Physical Activity", "Alcohol Use", "Health Plan", "Marital Status", "Gestational DM", "Cardiovascular Disease"
)


```

#Excluding missing data
```{r}
orig_N <- nrow(DATA)  # 86480

# 1. Age
step1 <- DATA %>% drop_na(Age)
NA_Age <- nrow(DATA) - nrow(step1)
NA_Age   # 0

# 2. Race
step2 <- step1 %>% drop_na(Race)
NA_Race <- nrow(step1) - nrow(step2)
NA_Race  # 12

# 3. Cholesterol Medication
step3 <- step2 %>% drop_na(`Cholesterol Medication Use`)
NA_CholMed <- nrow(step2) - nrow(step3)
NA_CholMed  # 5750

# 4. Education
step4 <- step3 %>% drop_na(Education)
NA_Education <- nrow(step3) - nrow(step4)
NA_Education  # 224

# 5. Income
step5 <- step4 %>% drop_na(Income)
NA_Income <- nrow(step4) - nrow(step5)
NA_Income  # 12335

# 6. BMI
step6 <- step5 %>% drop_na(BMI)
NA_BMI <- nrow(step5) - nrow(step6)
NA_BMI  # 4651

# 7. Ever Smoked
step7 <- step6 %>% drop_na(`Ever Smoked`)
NA_Smoked <- nrow(step6) - nrow(step7)
NA_Smoked  # 75

# 8. Physical Activity
step8 <- step7 %>% drop_na(`Physical Activity`)
NA_PhysAct <- nrow(step7) - nrow(step8)
NA_PhysAct  # 1067

# 9. Alcohol Use
step9 <- step8 %>% drop_na(`Alcohol Use`)
NA_Alcohol <- nrow(step8) - nrow(step9)
NA_Alcohol  # 1029

# 10. Health Plan
step10 <- step9 %>% drop_na(`Health Plan`)
NA_HealthPlan <- nrow(step9) - nrow(step10)
NA_HealthPlan  # 144

# 11. Marital Status
step11 <- step10 %>% drop_na(`Marital Status`)
NA_Marital <- nrow(step10) - nrow(step11)
NA_Marital  # 42

# 12. Gestational DM
step12 <- step11 %>% drop_na(`Gestational DM`)
NA_GDM <- nrow(step11) - nrow(step12)
NA_GDM  # 173

# 13. Cardiovascular Disease (FINAL EXCLUSION)
step13 <- step12 %>% drop_na(`Cardiovascular Disease`)
NA_CVD <- nrow(step12) - nrow(step13)
NA_CVD  

# Final N
final_N <- nrow(step13)
final_N  # 59826


```



# Attach to an object for export
```{r}
library(DiagrammeR)

figure1 <- grViz("
digraph flowchart {
     
      node [fontname = Helvetica, shape = rectangle, fontsize=20] 
      
      node1 [label = '@@1']
      node2 [label = '@@2']
      node3 [label = '@@3']
      node4 [label = '@@4']
      node5 [label = '@@5']
      node6 [label = '@@6']
      node7 [label = '@@7']
      node8 [label = '@@8']
      node9 [label = '@@9']
      node10 [label = '@@10']
      node11 [label = '@@11']
      node12 [label = '@@12']
      node13 [label = '@@13']
      
      node1 -> node2 -> node3 -> node4 -> node5 -> node6 -> node7 -> node8 -> node9 -> node10 -> node11 -> node12 -> node13
}

[1]: 'Records received from BRFSS n = 86480'
[2]: 'Excluding 12 individuals  with missing data on race n = 86468'
[3]: 'Excluding 5750 individuals with missing data on Cholesterol Medication Use n = 80718'
[4]: 'Excluding 224 individuals with missing data on Education  n = 80494'
[5]: 'Excluding 12335 individuals with missing data on Income  n = 68159'
[6]: 'Excluding 4651 individuals with missing data on BMI n = 63508'
[7]: 'Excluding 1152 individuals with missing data on Ever Smoked  n = 62356'
[8]: 'Excluding 75 individuals with missing data on Physical Activity  n = 62281'
[9]: 'Excluding 1067 individuals with missing data on Alcohol use   n = 61214'
[10]: 'Excluding 1029 individuals with missing data on Health plan n = 60185'
[11]: 'Excluding 144 individuals with missing data on Marital Status n = 60041'
[12]: 'Excluding 42 individuals with missing data on Gestational DM n = 59999'
[13]: 'Excluding 173 individuals with missing data on Cardiovascular Disease n = 59826'
")


figure1
```


# export figure

```{r}
library(DiagrammeRsvg)
figure1 %>%
  DiagrammeRsvg::export_svg() %>% # convert to SVG format
  charToRaw() %>% # converts SVG text string into binary format
  rsvg::rsvg_pdf("Figure 1.pdf") # the output file is named as "Figure 1"
```

#Selecting variables needed for analysis
```{r}
DATA <- DATA %>%
  drop_na(Age, Race, `Cholesterol Medication Use`, Education, Income, BMI, `Ever Smoked`, `Physical Activity`, `Alcohol Use`, `Health Plan`, `Marital Status`, `Gestational DM`, `Cardiovascular Disease`) 

```


#Table of Frequency distribution 
```{r}
table1(~ `Gestational DM`+ `Cardiovascular Disease` + Age + Race + `Cholesterol Medication Use` + Education + Income + BMI + `Ever Smoked` +
         `Physical Activity` + `Alcohol Use` + `Health Plan` + `Marital Status` ,
       data = DATA,
       caption = "TABLE1: TABLE OF DESCRIPTIVE STASTICS OF ASSOCIATION BETWEEN HISTORY OF GESTATIONAL DIABETES AND CARDIOVASCULAR DISEASE IN WOMEN AGED 40-64 IN THE UNITED STATES DURING 2023, BRFSS: (N=59,826)")
```

-  Table 1 shows the frequency distribution of selected characteristics among the study population (N = 59,826). The majority of participants were White (72.6%), married (59.6%), and had some college education or higher (77.5%). Obesity was highly prevalent, affecting 40.2% of participants, and 38.7% reported having cardiovascular disease. Only a small proportion had a history of gestational diabetes (1.7%). Most participants reported engaging in physical activity (76.2%) and had some form of health insurance (95.6%). Smoking and alcohol use were reported by 38.2% and 54.6% of participants, respectively.

-  Key observations: Cardiovascular disease and obesity were common in this population, while a history of gestational diabetes was relatively rare. The high prevalence of insurance and education suggests a relatively well-resourced study sample.


#Bar plot
```{r}
library(ggplot2)

ggplot(DATA, aes(x = Age, fill = `Cardiovascular Disease`)) +
  geom_bar(position = "fill") +
  scale_y_continuous(labels = scales::percent) +
  labs(title = "Age by Cardiovascular Disease", x = "Age category", y = "Percentage")


```


#Bar plot
```{r}
ggplot(DATA, aes(x = Race, fill = `Cardiovascular Disease`)) +
  geom_bar(position = "fill") +
  scale_y_continuous(labels = scales::percent) +
  labs(title = "Race by Cardiovascular Disease", x = "Race category", y = "Percentage")
```


#Bar plot
```{r}
ggplot(DATA, aes(x = `Gestational DM`, fill = `Cardiovascular Disease`)) +
  geom_bar(position = "fill") +
  scale_y_continuous(labels = scales::percent) +
  labs(title = "Gestational by Cardiovascular Disease", x = "Gestational DM category", y = "Percentage")
```


#Bar plot
```{r}
ggplot(DATA, aes(x = `Health Plan`, fill = `Cardiovascular Disease`)) +
  geom_bar(position = "fill") +
  scale_y_continuous(labels = scales::percent) +
  labs(title = "Health plan  by Cardiovascular Disease", x = "Health plan category", y = "Percentage")
```

#Bar plot
```{r}
ggplot(DATA, aes(x = `Marital Status`, fill = `Cardiovascular Disease`)) +
  geom_bar(position = "fill") +
  scale_y_continuous(labels = scales::percent) +
  labs(title = "Marital sttatus by Cardiovascular Disease", x = "Marital status category", y = "Percentage")
```


#Bar plot
```{r}
ggplot(DATA, aes(x = `Cholesterol Medication Use`, fill = `Cardiovascular Disease`)) +
  geom_bar(position = "fill") +
  scale_y_continuous(labels = scales::percent) +
  labs(title = "Cholesterol Medication Use by Cardiovascular Disease", x = "Cholesterol Medication Use category", y = "Percentage")
```

#Bar plot
```{r}
ggplot(DATA, aes(x = Education, fill = `Cardiovascular Disease`)) +
  geom_bar(position = "fill") +
  scale_y_continuous(labels = scales::percent) +
  labs(title = "Education by Cardiovascular Disease", x = "Education category", y = "Percentage")
```

#Bar plot
```{r}
ggplot(DATA, aes(x = Income, fill = `Cardiovascular Disease`)) +
  geom_bar(position = "fill") +
  scale_y_continuous(labels = scales::percent) +
  labs(title = "Income by Cardiovascular Disease", x = "Income category", y = "Percentage")
```

#Bar plot
```{r}
ggplot(DATA, aes(x = BMI, fill = `Cardiovascular Disease`)) +
  geom_bar(position = "fill") +
  scale_y_continuous(labels = scales::percent) +
  labs(title = "BMI by Cardiovascular Disease", x = "BMI category", y = "Percentage")
```

#Bar plot
```{r}
ggplot(DATA, aes(x = `Ever Smoked`, fill = `Cardiovascular Disease`)) +
  geom_bar(position = "fill") +
  scale_y_continuous(labels = scales::percent) +
  labs(title = "Ever smoked by Cardiovascular Disease", x = "Ever smoked category", y = "Percentage")
```

#Bar plot
```{r}
ggplot(DATA, aes(x = `Physical Activity`, fill = `Cardiovascular Disease`)) +
  geom_bar(position = "fill") +
  scale_y_continuous(labels = scales::percent) +
  labs(title = "Physical activity by Cardiovascular Disease", x = "Physical activity category", y = "Percentage")
```

#Bar plot
```{r}
ggplot(DATA, aes(x = `Alcohol Use`, fill = `Cardiovascular Disease`)) +
  geom_bar(position = "fill") +
  scale_y_continuous(labels = scales::percent) +
  labs(title = "Alcohol use by Cardiovascular Disease", x = "Alcogol use category", y = "Percentage")
```

# Crude logistic regression: only exposure
```{r}
crude_model <- glm(`Cardiovascular Disease` ~ `Gestational DM`,
                   data = DATA,
                   family = binomial(link = "logit"))
# Model summary
summary(crude_model)

```


#Extracting OR, CI AN P-value
```{r}
library(DT)
tidy_model <- tidy(crude_model) %>%
  mutate(
    OR = exp(estimate),
    lower.CI = exp(estimate - 1.96 * std.error),
    upper.CI = exp(estimate + 1.96 * std.error)
  )

print(tidy_model)

# Display the tidy_model table with horizontal scrolling
datatable(tidy_model, 
          options = list(scrollX = TRUE))  # Enable horizontal scrolling
```

-  Women with a history of gestational diabetes had approximately 13% higher odds of cardiovascular disease compared to women without a history of gestational diabetes (OR = 1.13, 95% CI: 1.00–1.28, p = 0.05). This association was borderline statistically significant, suggesting a modest increase in risk.

# Adjusted logistic regression
```{r}

adjusted_model <- glm(`Cardiovascular Disease` ~ `Gestational DM` + Age + `Marital Status` + 
                        `Health Plan` + Education + Race + Income + `Alcohol Use` + `Ever Smoked`,
                      data = DATA,
                      family = binomial(link = "logit"))

# Model summary
summary(adjusted_model)
```


#Extracting OR, CI AN P-value
```{r}
tidy_model1 <- tidy(adjusted_model) %>%
  mutate(
    OR = exp(estimate),
    lower.CI = exp(estimate - 1.96 * std.error),
    upper.CI = exp(estimate + 1.96 * std.error)
  )

print(tidy_model1)

# Display the tidy_model table with horizontal scrolling
datatable(tidy_model1, 
          options = list(scrollX = TRUE))  # Enable horizontal scrolling
```
-   Based on the results from the adjusted model, after adjusting for income, age, marital status, health plan, education, race, alcohol use, and smoking status, Gestational DM is significantly associated with Cardiovascular Disease.

-  Women with a history of gestational diabetes had approximately 41% higher odds of cardiovascular disease compared to women without a history of gestational diabetes (OR = 1.41, 95% CI: 1.24–1.61, p < 0.01).

-  Increasing age was significantly associated with higher odds of cardiovascular disease; compared to women aged 40–44 years, women aged 45–49, 50–54, 55–59, and 60–64 years had approximately 34% (OR = 1.34, 95% CI: 1.26–1.43, p < 0.01), 89% (OR = 1.89, 95% CI: 1.78–2.01, p < 0.01), more than twice the odds (OR = 2.29, 95% CI: 2.15–2.43, p < 0.01), and nearly three times the odds (OR = 2.75, 95% CI: 2.59–2.91, p < 0.01), respectively.

-  Marital status was significantly associated with cardiovascular disease; women who were never married had approximately 10% higher odds (OR = 1.10, 95% CI: 1.04–1.16, p < 0.01) and previously married women had approximately 11% higher odds (OR = 1.11, 95% CI: 1.07–1.16, p < 0.01) compared to women who were currently married.

-  Women without health insurance had approximately 28% lower odds of cardiovascular disease compared to those with insurance (OR = 0.72, 95% CI: 0.66–0.78, p < 0.01).

-  Educational attainment was protective; compared to women with less than high school education, high school graduates did not differ significantly (OR = 0.96, 95% CI: 0.87–1.05, p = 0.37), those with some college had approximately 8% lower odds (OR = 0.92, 95% CI: 0.84–1.01, p = 0.08), and college graduates had approximately 32% lower odds (OR = 0.68, 95% CI: 0.62–0.75, p < 0.01).

-  Black women had more than twice the odds of cardiovascular disease compared to White women (OR = 2.29, 95% CI: 2.15–2.43, p < 0.01), women of “Other” races had approximately 26% higher odds (OR = 1.26, 95% CI: 1.18–1.34, p < 0.01), and Hispanic women did not differ significantly from White women (OR = 1.05, 95% CI: 0.98–1.12, p = 0.14).

-  Income was inversely associated with cardiovascular disease; compared to low-income women, middle-income women had approximately 33% lower odds (OR = 0.67, 95% CI: 0.63–0.72, p < 0.01), and high-income women had approximately 51% lower odds (OR = 0.49, 95% CI: 0.45–0.52, p < 0.01).

-  Women who do not use alcohol had approximately 26% higher odds of cardiovascular disease compared to women who use alcohol (OR = 1.26, 95% CI: 1.22–1.31, p < 0.01).

-  Women who have never smoked had approximately 20% lower odds of cardiovascular disease compared to women who have ever smoked (OR = 0.80, 95% CI: 0.77–0.83, p < 0.01).

#Printing table
```{r}

library(flextable)
library(officer)

# Round all numeric columns to 4 decimal places
tidy_model_rounded <- tidy_model1 %>%
  mutate(across(where(is.numeric), ~ round(.x, 2)))

# Convert to flextable
ft_model <- flextable(tidy_model_rounded)

# Create Word document and add the table
doc <- read_docx()
doc <- body_add_par(doc, "Model Output Table", style = "heading 1")
doc <- body_add_flextable(doc, ft_model)

# Save to Word
print(doc, target = "model_output.docx")

```


#Checking for multicollinearity
```{r}
vif(adjusted_model)
```
- NO multicollinearity

#Checking for influencial cases
```{r}
cooks_dist <- cooks.distance(adjusted_model)

# Set threshold for influential points
threshold <- 4 / nrow(DATA)

# Identify points above the threshold
influential_points <- which(cooks_dist > threshold)

# Subset cooks_dist to only influential points
cooks_dist_influential <- cooks_dist[influential_points]

# Sort only the influential points in descending order
sorted_cooks_dist <- sort(cooks_dist_influential, decreasing = TRUE)
sorted_points <- names(sorted_cooks_dist)

# Make dataframe
influential_df <- data.frame(Point = sorted_points, Cooks_Distance = sorted_cooks_dist)
print(influential_df)


```


## Compare the adjusted model to the crude model with the lrtest function that compares log-likelihoods.
```{r}
# likelihood ratio test: compare two nested models
lrtest(crude_model, adjusted_model)
```
- The adjusted model provides a better fit than the reduced model.


#PsudoR2
```{r}
pR2(adjusted_model)

```
-  To assess model fit, a crude (null) model was first estimated, yielding a log-likelihood of –39,927.26. The adjusted model improved the log-likelihood to –37,223.30. The deviance (likelihood ratio) chi-square statistic (G²) was 5,407.93, indicating a statistically significant improvement over the crude model.

-  Several pseudo-R² measures were used to evaluate the model’s explanatory power:

-  McFadden's R² was 0.068, suggesting that the model accounts for approximately 6.8% of the variance in the outcome relative to the null model.

-  McKelvey & Zavoina's R² (r2ML) was 0.086, and Cragg & Uhler's (Nagelkerke) R² (r2CU) was 0.117, indicating that the model explains between 8.6% and 11.7% of the variance depending on the metric used.


## EFFECT MODIFICATION 

#Testing effect modification for age
```{r}
adjusted_model <- glm(`Cardiovascular Disease` ~ `Gestational DM` + Age + `Marital Status` + 
                        `Health Plan` + Education + Race + Income + `Alcohol Use` + `Ever Smoked`,
                      data = DATA,
                      family = binomial(link = "logit"))

interaction_model <- glm(`Cardiovascular Disease` ~ `Gestational DM`*Age +`Marital Status` + 
                        `Health Plan` + Education + Race + Income + `Alcohol Use` + `Ever Smoked`,
                      data = DATA,
                      family = binomial)
# Test the hypothesis with the lrtest
lrtest(adjusted_model, interaction_model)

```

-  Effect modification by age was assessed using a likelihood ratio test comparing a model with and without the interaction between gestational diabetes and age. The interaction was not statistically significant (χ²(4) = 5.84, p = 0.21), indicating that the association between GDM and CVD did not differ across age groups. Stratified analyses by age were therefore not performed.

#Testing effect modification for Race
```{r}
adjusted_model <- glm(`Cardiovascular Disease` ~ `Gestational DM` + Age + `Marital Status` + 
                        `Health Plan` + Education + Race + Income + `Alcohol Use` + `Ever Smoked`,
                      data = DATA,
                      family = binomial(link = "logit"))

interaction_model1 <- glm(`Cardiovascular Disease` ~ `Gestational DM`*Race + Age +`Marital Status` + 
                        `Health Plan` + Education + Income + `Alcohol Use` + `Ever Smoked`,
                      data = DATA,
                      family = binomial)


# Test the hypothesis with the lrtest
lrtest(adjusted_model, interaction_model1)


```
-  Effect modification by race was assessed using a likelihood ratio test comparing models with and without the interaction between gestational diabetes and race. The interaction was not statistically significant (χ²(3) = 0.59, p = 0.90), indicating that the association between GDM and CVD did not differ across racial groups. Stratified analyses by race were therefore not performed

#Testing effect modification for Education
```{r}
adjusted_model <- glm(`Cardiovascular Disease` ~ `Gestational DM` + Age + `Marital Status` + 
                        `Health Plan` + Education + Race + Income + `Alcohol Use` + `Ever Smoked`,
                      data = DATA,
                      family = binomial(link = "logit"))

interaction_model2 <- glm(`Cardiovascular Disease` ~ `Gestational DM`*Education + Race + Age +`Marital Status` + 
                        `Health Plan`  + Income + `Alcohol Use` + `Ever Smoked`,
                      data = DATA,
                      family = binomial)


# Test the hypothesis with the lrtest
lrtest(adjusted_model, interaction_model2)


```
- The likelihood ratio test comparing models with and without the interaction between gestational diabetes and education was not statistically significant (χ²(3) = 6.32, p = 0.10), indicating no evidence of effect modification by education.

#Testing effect modification for income
```{r}
adjusted_model <- glm(`Cardiovascular Disease` ~ `Gestational DM` + Age + `Marital Status` + 
                        `Health Plan` + Education + Race + Income + `Alcohol Use` + `Ever Smoked`,
                      data = DATA,
                      family = binomial(link = "logit"))

interaction_model3 <- glm(`Cardiovascular Disease` ~ `Gestational DM`*Income + Education + Race + Age +`Marital Status` + 
                        `Health Plan`   + `Alcohol Use` + `Ever Smoked`,
                      data = DATA,
                      family = binomial)


# Test the hypothesis with the lrtest
lrtest(adjusted_model, interaction_model3)


```


-  The likelihood ratio test comparing models with and without the interaction between gestational diabetes and income was statistically significant (χ²(2) = 12.31, p = 0.002), indicating that income modifies the association between gestational diabetes and cardiovascular disease.

#Adjusted Stratified Model by Income
```{r}
# Ensure numeric outcome and exposure
DATA$CVD_num <- ifelse(DATA$`Cardiovascular Disease` == "Yes", 1, 0)
DATA$GDM_num <- ifelse(DATA$`Gestational DM` == "History of GDM", 1, 0)

# Function to extract OR, CI, and p-value
extract_results <- function(model) {
  est <- coef(summary(model))["GDM_num", "Estimate"]
  se  <- coef(summary(model))["GDM_num", "Std. Error"]
  p   <- coef(summary(model))["GDM_num", "Pr(>|z|)"]
  
  OR  <- exp(est)
  LCL <- exp(est - 1.96 * se)
  UCL <- exp(est + 1.96 * se)
  
  data.frame(
    OR = round(OR, 2),
    CI = paste0(round(LCL, 2), "–", round(UCL, 2)),
    p_value = round(p, 3)
  )
}

# Stratified analysis by Income
income_levels <- levels(DATA$Income)
results_list <- list()

for (level in income_levels) {
  
  subset_data <- subset(DATA, Income == level)
  
  model <- glm(CVD_num ~ GDM_num + Age + Race + Education + `Alcohol Use` +
                 `Ever Smoked` + `Health Plan` + `Marital Status`,
               data = subset_data, family = binomial)
  
  results_list[[level]] <- cbind(
    Income = level,
    extract_results(model)
  )
}

# Combine all income-specific results into one table
income_table <- do.call(rbind, results_list)
income_table


```

-  Among low-income women, GDM was not significantly associated with CVD (OR = 0.77; 95% CI: 0.52–1.15; p = 0.203). Among middle-income women, the association was borderline non-significant (OR = 1.21; 95% CI: 0.99–1.47; p = 0.063), suggesting a possible trend toward increased CVD risk. In contrast, among high-income women, GDM was significantly associated with higher odds of CVD (OR = 1.60; 95% CI: 1.35–1.89; p < 0.001), indicating that high-income women with a history of GDM had approximately 60% higher odds of CVD compared with those without GDM.

-  These findings suggest that the effect of GDM on CVD varies by income level, with a stronger association observed among high-income women, even though higher income is generally protective against CVD in the overall population.

#Saving the table to my document
```{r}
library(flextable)
library(officer)
# Round all numeric columns to 4 decimal places
results_model_rounded <- income_table %>%
  mutate(across(where(is.numeric), ~ round(.x, 2)))

# Convert to flextable
ft_model <- flextable(results_model_rounded)

# Create Word document and add the table
doc <- read_docx()
doc <- body_add_par(doc, "Model Output Table", style = "heading 1")
doc <- body_add_flextable(doc, ft_model)

# Save to Word
print(doc, target = "model_output.docx")

```


#Unadjusted Stratified Model by Income
```{r}
# 1️⃣ Define the function
extract_unadj_results <- function(model) {
  est <- coef(summary(model))["GDM_num", "Estimate"]
  se  <- coef(summary(model))["GDM_num", "Std. Error"]
  p   <- coef(summary(model))["GDM_num", "Pr(>|z|)"]
  
  OR  <- exp(est)
  LCL <- exp(est - 1.96*se)
  UCL <- exp(est + 1.96*se)
  
  data.frame(
    OR = round(OR, 2),
    CI = paste0(round(LCL, 2), "–", round(UCL, 2)),
    p_value = round(p, 3)
  )
}

# 2️⃣ Run the Income unadjusted loop
income_levels <- levels(DATA$Income)
income_unadj_list <- list()

for (level in income_levels) {
  subset_data <- subset(DATA, Income == level)
  
  # Unadjusted model: only GDM
  model <- glm(CVD_num ~ GDM_num, data = subset_data, family = binomial)
  
  income_unadj_list[[level]] <- cbind(
    Income = level,
    extract_unadj_results(model)
  )
}

# 3️⃣ Combine results
income_unadj_table <- do.call(rbind, income_unadj_list)
income_unadj_table


```

#Income-Stratified Unadjusted Results

-  Among low-income women, GDM was not significantly associated with CVD (OR = 0.75; 95% CI: 0.52–1.08; p = 0.122), suggesting no clear effect in this subgroup. Among middle-income women, the association was essentially null (OR = 1.00; 95% CI: 0.83–1.20; p = 0.987), indicating no difference in CVD risk by GDM status. In contrast, among high-income women, GDM was significantly associated with higher odds of CVD (OR = 1.31; 95% CI: 1.11–1.53; p = 0.001), indicating that high-income women with a history of GDM had about 31% higher odds of CVD compared with high-income women without GDM.


#saving table in my document
```{r}
library(flextable)
library(officer)
# Round all numeric columns to 4 decimal places
results_model_rounded <- income_unadj_table %>%
  mutate(across(where(is.numeric), ~ round(.x, 2)))

# Convert to flextable
ft_model <- flextable(results_model_rounded)

# Create Word document and add the table
doc <- read_docx()
doc <- body_add_par(doc, "Model Output Table", style = "heading 1")
doc <- body_add_flextable(doc, ft_model)

# Save to Word
print(doc, target = "model_output.docx")

```
 

#Testing effect modification for Alcohol Use
```{r}
adjusted_model <- glm(`Cardiovascular Disease` ~ `Gestational DM` + Age + `Marital Status` + 
                        `Health Plan` + Education + Race + Income + `Alcohol Use` + `Ever Smoked`,
                      data = DATA,
                      family = binomial(link = "logit"))

interaction_model4 <- glm(`Cardiovascular Disease` ~ `Gestational DM`*`Alcohol Use` + Income + Education + Race + Age +`Marital Status` + 
                        `Health Plan`    + `Ever Smoked`,
                      data = DATA,
                      family = binomial)


# Test the hypothesis with the lrtest
lrtest(adjusted_model, interaction_model4)


```
 -  The likelihood ratio test comparing models with and without the interaction between gestational diabetes and alcohol use was highly statistically significant (χ²(1) = 13.39, p < 0.001), indicating that alcohol use modifies the association between gestational diabetes and cardiovascular disease



#Adjusted Stratified Model by Alcohol Use
```{r}
# Ensure outcome is numeric
DATA$CVD_num <- ifelse(DATA$`Cardiovascular Disease` == "Yes", 1, 0)
DATA$GDM_num <- ifelse(DATA$`Gestational DM` == "History of GDM", 1, 0)

# Function to run stratified model and extract OR + CI + p-value
get_strat_results <- function(level) {
  
  df_sub <- subset(DATA, `Alcohol Use` == level)
  
  model <- glm(CVD_num ~ GDM_num + Age + Race + Education + Income +
                 `Ever Smoked` + `Health Plan` + `Marital Status`,
               data = df_sub, family = binomial)
  
  # Extract log-OR, CI, p-value
  est <- coef(summary(model))["GDM_num", "Estimate"]
  se  <- coef(summary(model))["GDM_num", "Std. Error"]
  p   <- coef(summary(model))["GDM_num", "Pr(>|z|)"]
  
  OR  <- exp(est)
  CI_low  <- exp(est - 1.96 * se)
  CI_high <- exp(est + 1.96 * se)
  
  return(data.frame(
    Alcohol_Use = level,
    OR = round(OR, 2),
    CI = paste0(round(CI_low, 2), "–", round(CI_high, 2)),
    p_value = round(p, 3)
  ))
}

# Run for both strata
res_yes <- get_strat_results("Yes")
res_no  <- get_strat_results("No")

# Combine into ONE table
stratified_table <- rbind(res_yes, res_no)

stratified_table

```
 
 -  To assess whether the association between a history of gestational diabetes mellitus (GDM) and cardiovascular disease (CVD) differed by alcohol use, we conducted stratified analyses based on alcohol consumption status. The results provided evidence of effect modification.

-  Among women who reported alcohol use, GDM was significantly associated with higher odds of CVD (OR = 1.65; 95% CI: 1.40–1.95; p < 0.001). This indicates that women with a history of GDM who consumed alcohol had approximately 65% higher odds of CVD compared with those without a GDM history. In contrast, among women who did not report alcohol use, the association between GDM and CVD was smaller in magnitude and not statistically significant (OR = 1.07; 95% CI: 0.89–1.28; p = 0.468).

```{r}
library(flextable)
library(officer)
# Round all numeric columns to 4 decimal places
results_model_rounded <- stratified_table %>%
  mutate(across(where(is.numeric), ~ round(.x, 2)))

# Convert to flextable
ft_model <- flextable(results_model_rounded)

# Create Word document and add the table
doc <- read_docx()
doc <- body_add_par(doc, "Model Output Table", style = "heading 1")
doc <- body_add_flextable(doc, ft_model)

# Save to Word
print(doc, target = "model_output.docx")

```

 
#Unadjusted Stratified Model by Alcohol Use
```{r}
# Ensure numeric outcome and exposure
DATA$CVD_num <- ifelse(DATA$`Cardiovascular Disease` == "Yes", 1, 0)
DATA$GDM_num <- ifelse(DATA$`Gestational DM` == "History of GDM", 1, 0)

# Function to extract OR, CI, and p-value
extract_unadj_results <- function(model) {
  est <- coef(summary(model))["GDM_num", "Estimate"]
  se  <- coef(summary(model))["GDM_num", "Std. Error"]
  p   <- coef(summary(model))["GDM_num", "Pr(>|z|)"]
  
  OR  <- exp(est)
  LCL <- exp(est - 1.96*se)
  UCL <- exp(est + 1.96*se)
  
  data.frame(
    OR = round(OR, 2),
    CI = paste0(round(LCL, 2), "–", round(UCL, 2)),
    p_value = round(p, 3)
  )
}

# Stratified analysis by Alcohol Use
alcohol_levels <- levels(DATA$`Alcohol Use`)
alcohol_unadj_list <- list()

for (level in alcohol_levels) {
  subset_data <- subset(DATA, `Alcohol Use` == level)
  
  # Unadjusted model: only GDM
  model <- glm(CVD_num ~ GDM_num, data = subset_data, family = binomial)
  
  alcohol_unadj_list[[level]] <- cbind(
    Alcohol_Use = level,
    extract_unadj_results(model)
  )
}

# Combine results into one table
alcohol_unadj_table <- do.call(rbind, alcohol_unadj_list)
alcohol_unadj_table

```
 
#Alcohol Use – Unadjusted Results

-  Among women who reported alcohol use, GDM was significantly associated with higher odds of CVD (OR = 1.37; 95% CI: 1.18–1.59; p < 0.001), indicating that women with a history of GDM who consumed alcohol had approximately 37% higher odds of CVD compared with women without GDM.

-  In contrast, among women who did not report alcohol use, GDM was not significantly associated with CVD (OR = 0.86; 95% CI: 0.73–1.01; p = 0.059), suggesting no clear effect in this subgroup.

#Key Interpretation

-  Alcohol users: GDM increases the risk of CVD, even in unadjusted models.

-  Non-users: The association is weaker and not statistically significant.


```{r}
library(flextable)
library(officer)
# Round all numeric columns to 4 decimal places
results_model_rounded <- alcohol_unadj_table %>%
  mutate(across(where(is.numeric), ~ round(.x, 2)))

# Convert to flextable
ft_model <- flextable(results_model_rounded)

# Create Word document and add the table
doc <- read_docx()
doc <- body_add_par(doc, "Model Output Table", style = "heading 1")
doc <- body_add_flextable(doc, ft_model)

# Save to Word
print(doc, target = "model_output.docx")

```
 


 
#Testing effect modification for ever smoked
```{r}
adjusted_model <- glm(`Cardiovascular Disease` ~ `Gestational DM` + Age + `Marital Status` + 
                        `Health Plan` + Education + Race + Income + `Alcohol Use` + `Ever Smoked`,
                      data = DATA,
                      family = binomial(link = "logit"))

interaction_model5 <- glm(`Cardiovascular Disease` ~ `Gestational DM`*`Ever Smoked` + `Alcohol Use` + Income + Education + Race + Age +`Marital Status` + 
                        `Health Plan`,
                      data = DATA,
                      family = binomial)


# Test the hypothesis with the lrtest
lrtest(adjusted_model, interaction_model5)


```
 
 - The likelihood ratio test comparing models with and without the interaction between gestational diabetes and smoking status was not statistically significant (χ²(1) = 0.56, p = 0.45), indicating no evidence of effect modification by smoking.
 

#MEDIATION ANALYSIS

##Mediation – Cholesterol Medication Use
```{r}
library(mediation)
# Convert outcome to numeric 0/1 for the mediation package
DATA$CVD_num <- ifelse(DATA$`Cardiovascular Disease` == "Yes", 1, 0)
DATA$GDM_num <- ifelse(DATA$`Gestational DM` == "History of GDM", 1, 0)

#Recode Cholesterol Medication Use into a binary numeric variable and creating a new variable called chol_num.
DATA$chol_num <- ifelse(DATA$`Cholesterol Medication Use` == "Yes", 1, 0)

# Mediator model, This is the mediator model required for causal mediation analysis.
med.fit.chol <- glm(chol_num ~ GDM_num + Age + Race + Education + Income + `Health Plan` + `Marital Status` + `Alcohol Use` + `Ever Smoked`,
                    data = DATA, family = binomial)

# Outcome model
out.fit.chol <- glm(CVD_num ~ GDM_num + chol_num + Age + Race + Education + Income + `Health Plan` + `Marital Status` + `Alcohol Use` + `Ever Smoked`,
                    data = DATA, family = binomial) #This estimates:The direct effect of GDM on CVD (after adjusting for Cholesterol Medication Use).The association between the mediator (Cholesterol Medication Use) and the outcome.

#Applies the mediate() function from the mediation package.
med.chol <- mediate(med.fit.chol, out.fit.chol,
                    treat = "GDM_num", mediator = "chol_num",
                    boot = TRUE, sims = 1000) #The function then estimates:ACME (Average Causal Mediation Effect) → indirect effect through physical activity. ADE (Average Direct Effect) → direct effect not through physical activity. Total effect. Proportion mediated

summary(med.chol)

```

-  Cholesterol medication use did not significantly mediate the association between a history of gestational diabetes and cardiovascular disease. The average causal mediation effect (ACME) was 0.00 (95% CI: -0.00–0.01, p = 0.49), indicating that cholesterol medication use explained approximately 0.08 (8%) of the total effect (95% CI: 0.05–0.11, p = < 0.001). The average direct effect (ADE) remained significant (ADE = 0.07, 95% CI: 0.05–0.10, p < 0.001), and the prop mediated by gestational diabetes on cardiovascular disease was 0.03 (95% CI: -0.07–0.12, p = 0.49). These results suggest that cholesterol medication use does not mediate the relationship, and the effect of gestational diabetes on cardiovascular disease is largely direct.


#Mediation – Physical Activity
```{r}
# Create mediator variable
DATA$pa_num <- ifelse(DATA$`Physical Activity` == "Yes", 1, 0)

# Mediator model (predicting PA)
med.fit.pa <- glm(
  pa_num ~ GDM_num + Age + Race + Education + Income + 
    `Marital Status` + `Health Plan` + `Alcohol Use` + `Ever Smoked`,
  data = DATA, 
  family = binomial
)

# Outcome model (predicting CVD)
out.fit.pa <- glm(
  CVD_num ~ GDM_num + pa_num + Age + Race + Education + Income +
    `Marital Status` + `Health Plan` + `Alcohol Use` + `Ever Smoked`,
  data = DATA,
  family = binomial
)

# Mediation analysis
med.pa <- mediate(med.fit.pa, out.fit.pa, treat = "GDM_num",
mediator = "pa_num", boot = TRUE, sims = 1000
)

summary(med.pa)


```

- Physical Activity did not significantly mediate the association between a history of gestational diabetes and cardiovascular disease. The average causal mediation effect (ACME) was -0.00 (95% CI: -0.00–0.00, p = 0.53), indicating that physical Activity explained approximately 0.08 (8%) of the total effect (95% CI: 0.05–0.11, p = < 0.001). The average direct effect (ADE) remained significant (ADE = 0.08, 95% CI: 0.05–0.11, p < 0.001), and the prop mediated by gestational diabetes on cardiovascular disease was -0.01 (95% CI: -0.06–0.03, p = 0.53). These results suggest that physical Activity does not mediate the relationship, and the effect of gestational diabetes on cardiovascular disease is largely direct.

#Mediation – BMI

#Recode BMI as an ordered factor
```{r}
DATA$BMI_ord <- ordered(DATA$BMI,
                        levels = c("Underweight", "Normal weight", 
                                   "Overweight", "Obese"))
#Convert the ordinal factor into integer scores (1, 2, 3, 4)
DATA$BMI_num <- as.numeric(DATA$BMI_ord)

```


```{r}

# Mediator model (ordinal BMI treated as numeric score)
med.fit.bmi <- lm(BMI_num ~ GDM_num + Age + Race + Education + Income + `Health Plan` + `Marital Status` + `Alcohol Use` + `Ever Smoked`,  data = DATA)

# Outcome model
out.fit.bmi <- glm(CVD_num ~ GDM_num + BMI_num + Age + Race + Education + Income + `Health Plan` + `Marital Status` + `Alcohol Use` + `Ever Smoked`, data = DATA, family = binomial)

# Mediation
med.bmi <- mediate(med.fit.bmi, out.fit.bmi, treat = "GDM_num",
mediator = "BMI_num", boot = TRUE, sims = 1000)

summary(med.bmi)

```

-  Mediation analysis was conducted to examine whether BMI, cholesterol medication use, and physical activity mediated the association between a history of gestational diabetes and cardiovascular disease.

-  BMI significantly mediated the association between a history of gestational diabetes and cardiovascular disease. The average causal mediation effect (ACME) was 0.01 (95% CI: 0.00–0.01, p = 0.02), and the total effect of gestational diabetes on cardiovascular disease was 0.08 (95% CI: 0.05–0.11, p < 0.001). The average direct effect (ADE) remained significant (ADE = 0.07, 95% CI: 0.04–0.10, p < 0.001), BMI accounted for approximately (10%) of the total effect (95% CI: 0.02–0.19, p = 0.02).  These results suggest that physical activity partially mediates the relationship, but a substantial direct effect of gestational diabetes on cardiovascular disease persists.




