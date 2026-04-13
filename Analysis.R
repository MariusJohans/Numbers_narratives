
##=============================================================================
##
## This code was written in  RStudio 2022.07.1+554 "Spotted Wakerobin"
## release. Functions and package compatibility may be subject to
## change.
##
##=============================================================================

## Libraries
pkgs <- c(
  "foreign","readr","lavaan","semPlot","psych","apaTables","memisc",
  "car","readxl","knitr","e1071","effsize","ltm","mice",
  "naniar","finalfit","writexl","semTools","MASS","simsem","simr",
  "ordinal","dplyr","tidyr","Hmisc","weights","ggplot2"
)
for (p in pkgs) {
  if (!require(p, character.only = TRUE)) {
    install.packages(p)
    library(p, character.only = TRUE)
  }
}

df  <- read_excel("Data.xlsx",  col_names = TRUE)

##=============================================================================
##
## Descriptive statistics
##
##=============================================================================

table(df$Gender, df$InTime)
table(df$Gender, df$Dropout)
prop.table(table(df$Gender, df$InTime),  margin = 1)
prop.table(table(df$Gender, df$Dropout), margin = 1)
prop.table(table(df3$Gender, df3$InTime),  margin = 1)
prop.table(table(df3$Gender, df3$Dropout), margin = 1)

## Bar plot: completion rate by gender (395)
ggplot(df, aes(x = Gender, fill = InTime)) +
  geom_bar(position = "fill") +
  labs(
    title = "",
    x = "Kjonn",
    y = "Andel",
    fill = "Fullfort i tid"
  ) +
  scale_y_continuous(labels = scales::percent_format()) +
  scale_fill_manual(values = c("J" = "darkolivegreen", "N" = "aquamarine3")) +
  theme_minimal()

## Bar plot, for Dropout by gender (395)
ggplot(df, aes(x = Gender, fill = Dropout)) +
  geom_bar(position = "fill") +
  labs(
    title = "Title",
    x = "Kjonn",
    y = "Andel",
    fill = "Frafall"
  ) +
  scale_y_continuous(labels = scales::percent_format()) +
  scale_fill_manual(values = c("J" = "darkolivegreen", "N" = "aquamarine3")) +
  theme_minimal()

## Completion and dropout rates over time, by gender
df <- df %>%
  mutate(
    InTime_bin = ifelse(InTime == "J", 1, 0),
    Dropout_bin = ifelse(Dropout == "J", 1, 0)
  )
df4 <- df4 %>%
  mutate(
    InTime_bin = ifelse(InTime == "J", 1, 0),
    Dropout_bin = ifelse(Dropout == "J", 1, 0)
  )

## Summarize by year and gender
rates_by_year_gender <- df %>%
  group_by(AdmissionYear, Gender) %>%
  summarise(
    n = n(),
    InTime_rate = mean(InTime_bin, na.rm = TRUE),
    Dropout_rate = mean(Dropout_bin, na.rm = TRUE)
  ) %>%
  ungroup()

rates_by_year_gender <- df4 %>%
  group_by(AdmissionYear, Gender) %>%
  summarise(
    n = n(),
    InTime_rate = mean(InTime_bin, na.rm = TRUE),
    Dropout_rate = mean(Dropout_bin, na.rm = TRUE)
  ) %>%
  ungroup()

## Average age - 395
ggplot(df2, aes(x = df2$AdmissionYear, y = df2$Average_age)) +
  geom_line() +
  labs(
    title = "",
    x = "Admission year",
    y = "Average age"
  ) +
  theme_minimal()

## Linear models
m_age <- lm(df2$Average_age ~ df2$AdmissionYear)

## Normality of residuals
shapiro.test(residuals(m_age))
## p > .88, great -> Null hypothesis is "The residuals are normally 
## distributed", we don't have grounds to dismiss this. 

## Homoscedasticity
bptest(m_age)
## The residual variance is constant (homoscedasticity holds), no evidence
## of heteroscedasticity

## Independence
durbinWatsonTest(m_age)
## Durbin-Watson test (independence test): Residuals are independent 
## (no autocorrelation), p = .45 -> fail to reject H0, No evidence of 
## autocorrelation.

## For dropout
m_dropout <- lm(df2_both$Dropout_rate ~ df2_both$AdmissionYear)
summary(m_dropout)
shapiro.test(residuals(m_dropout))
bptest(m_dropout)

summary(m_age) 
ggplot(df2, aes(x = AdmissionYear, y = Average_age)) +
  geom_point(alpha = 0.6) +
  geom_smooth(method = "lm", se = TRUE, color = "cyan3") +
  labs(
    title = "PED395",
    x = "Admission year",
    y = "Average age"
  ) +
  theme_minimal()
df$AdmissionYear <- factor(df$AdmissionYear, ordered = TRUE)
jonckheere.test(df$Alder_opptak, df$AdmissionYear) ## All good for 395


## Plot 1
ggplot(rates_by_year_gender, aes(x = AdmissionYear, 
                                 y = InTime_rate, color = Gender)) +
  geom_line(linewidth = 1.2) +
  geom_point() +
  labs(
    title = "Rate - Completion in time",
    x = "Opptak",
    y = "Andel",
    color = "Gender"
  ) +
  scale_y_continuous(labels = scales::percent_format(accuracy = 1)) +
  theme_minimal()

## Plot 1(2)
ggplot(df2, aes(x = df2$AdmissionYear, y = df2$Completion_rate)) +
  geom_line() +
  labs(
    title = "Rate: Completion in time",
    x = "Admission year",
    y = "Completion rate"
    ) +
  scale_y_continuous(labels = scales::percent_format(accuracy = 1)) +
  theme_minimal()

ggplot(df2_both, aes(x = AdmissionYear, 
                     y = Completion_rate, 
                     color = Program)) +
  geom_line(size = 1.2) +
  labs(
    title = "Rate: Completion in time",
    x = "Admission year",
    y = "Completion rate",
    color = "Program"
  ) +
  scale_y_continuous(labels = scales::percent_format(accuracy = 1)) +
  theme_minimal()

ggplot(df2_three, aes(x = AdmissionYear, 
                     y = Completion_rate, 
                     color = Program)) +
  geom_line(size = 1.2) +
  labs(
    title = "Rate: Completion in time",
    x = "Admission year",
    y = "Completion rate",
    color = "Program"
  ) +
  scale_y_continuous(labels = scales::percent_format(accuracy = 1)) +
  theme_minimal()


ggplot(df2, aes(x = df2$AdmissionYear, y = df2$Dropout_rate)) +
  geom_line() +
  labs(
    title = "Rate: Dropout",
    x = "Admission year",
    y = "Dropout rate"
  ) +
  scale_y_continuous(labels = scales::percent_format(accuracy = 1)) +
  theme_minimal()


ggplot(rates_by_year_gender, aes(x = AdmissionYear, y = Dropout_rate, 
                                 color = Gender)) +
  geom_line(linewidth = 1.2) +
  geom_point() +
  labs(
    title = "Title",
    x = "Opptak",
    y = "Frafall",
    color = "Gender"
  ) +
  scale_y_continuous(labels = scales::percent_format(accuracy = 1)) +
  theme_minimal()

## More models
model_in_time <- glm(df2$Completion_rate ~ df2$AdmissionYear)
summary(model_in_time)

model0 <- lm(df2$Completion_rate ~ df2$AdmissionYear)
summary(model0)

model_dropout2 <- glm(df2$Dropout_rate ~ df2$AdmissionYear +
                        df2$Average_age)
summary(model_dropout2)

model_in_time <- glm(InTime_bin ~ Gender + AdmissionYear, data = df, 
                     family = binomial)
summary(model_in_time)
model_in_time <- glm(InTime_bin ~ AdmissionYear, data = df, 
                     family = binomial)
summary(model_in_time)

model_dropout <- glm(Dropout_bin ~ Gender + AdmissionYear, data = df, 
                     family = binomial)
model_dropout <- glm(Dropout_bin ~ AdmissionYear, data = df, 
                     family = binomial)
summary(model_dropout)

## Proportion of students finishing in time by gender
table(df$InTime, df$Gender)
prop.table(table(df$InTime, df$Gender), margin = 2)

df %>%
  group_by(AdmissionYear, Gender) %>%
  summarise(prop_in_time = mean(InTime == "J")) %>%
  ggplot(aes(x = AdmissionYear, y = prop_in_time, color = Gender)) +
  geom_line() + labs(y = "Proportion in time", title = "Trend over time")

chisq.test(table(df$InTime, df$Gender))

df$InTime_bin <- ifelse(df$InTime == "J", 1, 0)
df$Gender_bin <- ifelse(df$Gender == "F", 1, 0)  

model1 <- glm(InTime_bin ~ Alder_opptak + Gender_bin + AdmissionYear, data = df, family = "binomial")
summary(model1)

model2 <- glm(InTime_bin ~ AdmissionYear + Alder_opptak + Gender_bin, data = df, family = "binomial")
summary(model2)

model3 <- glm(InTime_bin ~ AdmissionYear * Gender_bin + Alder_opptak, data = df, family = "binomial")
summary(model3)

df$Outcome <- with(df, ifelse(Dropout == "J", "Dropout",
                              ifelse(InTime == "J", "InTime", "Late")))
df$Outcome <- factor(df$Outcome, levels = c("InTime", "Late", "Dropout"))
library(nnet)
model4 <- multinom(Outcome ~ Gender_bin + Alder_opptak + AdmissionYear, 
                   data = df)
summary(model4)

exp(c(-0.2841, 0.3509))
## [1] 0.7525 (Late vs InTime) - Non-significant
## [2] 1.4202 (Dropout vs InTime)
## INTERPRETATION: Females - 42% higher chance of dropping out!

## p-values
## Get coefficients and standard errors
coefs <- summary(model4)$coefficients
ses   <- summary(model4)$standard.errors

## Compute z and p-values
zvals <- coefs / ses
pvals <- 2 * (1 - pnorm(abs(zvals)))
round(pvals, 4)

## Holds after adjusting for age at admission and year of admission! Very, very
## important finding.

##=============================================================================
##
## END
##
##=============================================================================