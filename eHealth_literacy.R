install.packages(c("psych", "gtsummary", "MASS"))

library(tidyverse)
library(readxl)
library(psych)
library(gtsummary)
library(MASS)

#Data Import

df <- read_excel("C:\\Users\\riajc\\OneDrive\\Desktop\\R_programming\\eHealth_literacy\\eHealth.xlsx")

view(df)

head(df)

#Data Filtering

df <- df %>%
  filter(consent != "no") %>%
  dplyr::select(-consent)

df$gender <- factor(df$gender,
                    levels = c("male", "female"),
                    labels = c("Male", "Female"))
df$age <- as.numeric(df$age)


df$education_level <- factor(df$education_level,
                             levels = c("no_education","primary","secondary","hsc","degree"),
                             labels = c("No Education","Primary","Secondary","HSC","Degree"))

df$family_income <- factor(df$family_income,
                           levels = c("less_10k","10k_20k","20k_30K","more_30k"),
                           labels = c("<10k","10k-20k","20k-30k",">30k"))


df$self_medication <- ifelse(df$self_medication == "yes", 1, 0)

df$doctor_visit_online <- ifelse(df$online_doctor_visit == "yes", 1, 0)

df$health_habit_change <- ifelse(df$health_habit_change == "yes", 1, 0)


df$barrier_cost <- ifelse(df$data_cost_barrier == "yes_expensive",1,0)

df$barrier_speed <- ifelse(df$internet_speed_barrier=="slow",1,0)

df$barrier_english <- ifelse(df$english_language_barrier=="yes_hard",1,0)

df$barrier_privacy <- ifelse(df$privacy_barrier=="yes_afraid",1,0)



eheals_items <- df %>% dplyr::select(starts_with("eheals_c"))

df$eHEALS_score <- rowMeans(eheals_items, na.rm = TRUE)


# Check internal consistency
alpha(eheals_items)$total$raw_alpha


#Validity Tests
#Kaiser-Meyer-Olkin(KMO)
#Bartlett's Test of Sphericity

KMO(eheals_items)
cortest.bartlett(cor(eheals_items), n = nrow(df))


#Gender-wise summary of demographics and eHEALS score
tbl_summary(df, by=gender)

#Research Question-1 Gender Differences
#Chi-square test
chisq.test(table(df$gender,df$internet_health_3m))

chisq.test(table(df$gender,df$first_action_sick))

chisq.test(table(df$gender,df$trust_most))
#From this test we noticied that the p-value is grater than 0.05 so we can not reject the null hypothesis here.


#Visualization 
ggplot(df,aes(x = internet_health_3m, fill = gender))+
  geom_bar(position = "dodge")+
  labs(title = "Internet Use for Health by Gender")

# Research Question-2 Gender Gap in eHealth Literacy
#Independent sample t-test

t.test(eHEALS_score ~ gender,data = df)


#Visualization - Boxplot
ggplot(df,aes(x=gender, y=eHEALS_score, fill = gender))+
  geom_boxplot()+
  labs(title = "eHealth Literacy Score by Gender")


# Research Question-3 Digital Barriers by Gender
tbl_summary(df, by=gender,
            include = c(barrier_cost,barrier_speed,
                        barrier_english,barrier_privacy))

# Biggest Barrier Visualization
ggplot(df,aes(x=biggest_barrier, fill = gender))+
  geom_bar(position = "dodge")
labs(title = "Biggest Digital Barrier by Gender")


# Research Question-4 Bivariate Analysis
# eHEALS vs Health habit change, Self-medication, Doctor visit

t.test(eHEALS_score ~ health_habit_change, data = df)


#Fake News Belief (ANOVA)
model <- aov(eHEALS_score ~ fake_news_belief, data = df)
summary(model)


#Multivariate Analysis
#Binary Logistic Regression
b_model <- glm(health_habit_change ~ eHEALS_score+
      gender+education_level,
    data = df, family = "binomial")

summary(b_model)

#Here from the p-value we can say that habit change does not affect on the gender


# Ordianl Regression
o_model <- polr(as.factor(fake_news_belief)~eHEALS_score+gender+
       education_level,data = df, Hess = TRUE)
summary(o_model)


# Key Findings
#Gender differences exist in digital health behavior
#Higher eHEALS -> healthier online decisions
#Barriers disproportionately affect females
#Low literacy linked to fake health news belief

#Conclusion
#Digital gender divide presists in helath information access
#eHealth literacy is a critical porective factor
#Policy focus needed on language, cost, and privacy barriers


