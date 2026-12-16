
library(here)
library(janitor)
library(lme4)
library(broom.mixed)
library(plyr)
library(ggh4x)
library(patchwork)
library(tidyverse)
library(ggeffects)
library(ggfun)
library(ggimage)


load("data_prep.RData")

data_prep
colnames(data_prep)


# antwortid: respondent identifier
# value: vignette evaluation (0-10)
# block_extract: vignette block (1-12)
# vignette_extract: vignette number (1-10)
# order: at which stage of the survey (1-10) was this vignette presented
# v_variables: vignette characteristics (religion, religiosity, gender, country of origin (coo), city of origin, hobby1, hobby2, parental occupation (ses))
# r_ and other variables: respondent characteristics (gender, education, age, religion/religion in English (short), religiosity (binary: big role/not big role, like vignette), religiosity (continuous)),
# named hobbies, importance of religion, praying frequency, church/mosque attendance
# different_gender: do vignette and respondent differ in gender?
# same_country: do vignette and respondent have the same country of origin?



# Combine information on religion and religiosity in single variables
# (v_relig_role for vignette and r_relig_role for respondent)

data_prep_group <- data_prep %>%
  mutate(
    v_relig_role = case_when(
        v_religion == "Muslim" & v_religiosity_role == "Low Religiosity"~"Secular Muslims",
        v_religion == "Muslim" & v_religiosity_role == "High Religiosity"~"Religious Muslims",
        v_religion == "Christ" & v_religiosity_role == "Low Religiosity"~"Secular Christians",
        v_religion == "Christ" & v_religiosity_role == "High Religiosity"~"Religious Christians",
        ) %>% fct_relevel("Secular Muslims", "Religious Muslims", "Secular Christians", "Religious Christians"),
    r_relig_role = case_when(
      r_religion == "keiner"~"Religious Nones",
      r_religion == "Islam" & r_religiosity_role == "Low Religiosity"~"Secular Muslims",
      r_religion == "Islam" & r_religiosity_role == "High Religiosity"~"Religious Muslims",
      r_religion == "Christentum" & r_religiosity_role == "Low Religiosity"~"Secular Christians",
      r_religion == "Christentum" & r_religiosity_role == "High Religiosity"~"Religious Christians"
      )
    ) %>%
  filter(!is.na(r_relig_role))



### Figure: Distribution of evaluations ###

data_prep_group %>%
  summarize(
    mean_val = mean(value, na.rm = TRUE),
    sd_val = sd(value, na.rm = TRUE),
    sh_5 = mean(value < 6, na.rm = TRUE),
    sh_4 = mean(value < 5, na.rm = TRUE),
    sh_3 = mean(value < 4, na.rm = TRUE),
    ) 


data_prep_group %>%
  group_by(value) %>%
  summarise(n = n()) %>%
  mutate(freq = 100* n / sum(n)) %>%
  ggplot(aes(x = as.factor(value), y = freq)) +
  geom_col() +
  labs(
    x = "Evaluation",
    y = "Frequency in %"
  )+
  theme_classic()

ggsave(filename=paste0("fig4_evaluations.pdf"), bg = "transparent", height=4, width=7)



### Figure: Size of religious and religiosity groups ###

# only by religion
freqs_group <- data_prep_group %>%
  distinct(antwortid, r_religion_short, r_religiosity_role) %>%
  mutate(r_relig_role = r_religion_short) %>%
  group_by(r_relig_role) %>%
  summarise(n = n()) %>%
  mutate(
    freq = 100* n / sum(n),
    freq = paste(as.character(round(freq, 0)), "%"),
    lab = paste0(n, " (", freq, ")")
    )


# by religion and religiosity
freqs_group_religiosity <- data_prep_group %>%
  distinct(antwortid, r_religion, r_relig_role) %>%
  filter(r_relig_role != "Religious Nones") %>%
  group_by(r_relig_role, r_religion) %>%
  summarise(n = n()) %>%
  group_by(r_religion) %>%
  mutate(
    freq = 100* n / sum(n)
  ) %>%
  ungroup() %>%
  mutate(
    freq = paste(as.character(round(freq, 0)), "%"),
    lab = paste0(n, " (", freq, ")")
    )


freqs_group %>% mutate(group = "Religion") %>%
  bind_rows(freqs_group_religiosity %>% mutate(group = "Religion and Religiosity")) %>%
  mutate(r_relig_role = case_when(
    r_relig_role == "Christians"~"Christian",
    r_relig_role == "Muslims"~"Muslim",
    r_relig_role == "Religious Nones"~"Religious\nNone",
    r_relig_role == "Secular Christians"~"Secular\nChristian",
    r_relig_role == "Religious Christians"~"Religious\nChristian",
    r_relig_role == "Secular Muslims"~"Secular\nMuslim",
    r_relig_role == "Religious Muslims"~"Religious\nMuslim"
    )) %>%
  mutate(r_relig_role = fct_relevel(r_relig_role, "Religious\nNone", "Christian", "Muslim", "Secular\nChristian", "Religious\nChristian", "Secular\nMuslim", "Religious\nMuslim")) %>%
  ggplot(aes(x = r_relig_role, y = n)) +
  geom_col() +
  geom_text(aes(label = lab), vjust = -1) +
  theme_classic() +
  facet_grid(~group, scales = "free_x") +
  force_panelsizes(cols = c(3, 4)) +
  labs(
    x = "",
    y = "Number of respondents"
    ) +
  lims(y = c(0, 650))


ggsave(filename=paste0("fig3_religion.pdf"), bg = "transparent", height=4, width=7)



### Differences in characteristics and evaluation ###


# list of default model covariates
descriptive_covariates <- paste(
  "v_gender",
  "v_coo",
  "v_hobby1",
  "v_hobby2",
  "v_ses",
  "v_city",
  "r_gender",
  "r_edu",
  "r_age",
  sep = "+")


# Create covariates that capture similarity or dissimilarity between
# vignette and respondent
data_prep_descriptive <- data_prep_group %>%
  mutate(
    different_gender = different_gender %>% fct_relevel("same"),
    different_religion = 
      case_when(
        r_religion == "Christentum" & v_religion == "Christ"~"same",
        r_religion == "Islam" & v_religion == "Muslim"~"same",
        TRUE~"different"
        ) %>% fct_relevel("same"),
    different_religiosity_role = ifelse(v_religiosity_role == r_religiosity_role, "same", "different") %>% fct_relevel("same"),
    different_country = same_country %>% fct_relevel("same"),
    v_hobbies_cinema     = ifelse(v_hobby1 == "geht gern ins Kino", 1, 0),
    v_hobbies_sport    = ifelse(v_hobby1 == "macht gern Sport", 1, 0),
    v_hobbies_friends  = ifelse(v_hobby1 == "trifft sich gern mit Freunden", 1, 0),
    v_hobbies_music    = ifelse(v_hobby2 == "und hört gern Musik.", 1, 0),
    v_hobbies_reading    = ifelse(v_hobby2 == "und liest gern.", 1, 0),
    v_hobbies_tvseries   = ifelse(v_hobby2 == "und schaut gern Serien und Filme.", 1, 0),

    r_hobbies_cinema = case_when(
      hobbies_cinema == "not named"~0,
      hobbies_cinema == "named"~1,
      hobbies_cinema == "question not asked"~NA_real_
    ),

    r_hobbies_sport = case_when(
      hobbies_sport == "not named"~0,
      hobbies_sport == "named"~1,
      hobbies_sport == "question not asked"~NA_real_
      ),
    
    r_hobbies_friends = case_when(
      hobbies_friends == "not named"~0,
      hobbies_friends == "named"~1,
      hobbies_friends == "question not asked"~NA_real_
      ),
    
    r_hobbies_music = case_when(
      hobbies_music == "not named"~0,
      hobbies_music == "named"~1,
      hobbies_music == "question not asked"~NA_real_
      ),
    
    r_hobbies_reading = case_when(
      hobbies_reading == "not named"~0,
      hobbies_reading == "named"~1,
      hobbies_reading == "question not asked"~NA_real_
      ),
    
    r_hobbies_tvseries = case_when(
      hobbies_tvseries == "not named"~0,
      hobbies_tvseries == "named"~1,
      hobbies_tvseries == "question not asked"~NA_real_
      ),

    both_cinema = ifelse(v_hobbies_cinema == 1 & r_hobbies_cinema == 1, 1, 0),
    both_sport = ifelse(v_hobbies_sport == 1 & r_hobbies_sport == 1, 1, 0),
    both_friends = ifelse(v_hobbies_friends == 1 & r_hobbies_friends == 1, 1, 0),
    both_music = ifelse(v_hobbies_music == 1 & r_hobbies_music == 1, 1, 0),
    both_reading = ifelse(v_hobbies_reading == 1 & r_hobbies_reading == 1, 1, 0),
    both_tvseries = ifelse(v_hobbies_tvseries == 1 & r_hobbies_tvseries == 1, 1, 0),

    sum_different_hobbies = 2 - (both_cinema + both_sport + both_friends + both_music + both_reading + both_tvseries)

    ) 


variable_list <- c("different_gender", "different_country", "sum_different_hobbies", "different_religion", "different_religiosity_role")



# Function for descriptive models
run_descriptive_model <- function(focal_variable = "different_gender", data_prep = data_prep_descriptive, descriptive_covariates = descriptive_covariates) {

data_prep %>% 
  lmer(paste0("value~", focal_variable, "+", descriptive_covariates, "+(1|antwortid)"), data = .) %>%
  tidy(conf.int = TRUE) %>%
  mutate(
    focal_variable = focal_variable,
    focal_variable_add = paste0(focal_variable, "different")
    )

}


rename_variables <- tribble(
  ~var_name, ~var_formatted, ~var_order,
  "different_genderdifferent", "Different Gender", 1,
  "different_countrydifferent", "Different Country of Origin", 2,
  "sum_different_hobbies", "Different Leisure Time Activity", 3,
  "different_religiondifferent", "Different Religion", 4,
  "different_religiosity_roledifferent", "Different Religiosity", 5,
  )



variable_list %>% 
  map(run_descriptive_model, data_prep = data_prep_descriptive, descriptive_covariates = descriptive_covariates) %>%
  bind_rows() %>% 
  filter(term %in% focal_variable | term %in% focal_variable_add) %>%
  mutate(
    estimate_formatted = prettyNum(round(estimate, 2), nsmall = 2),
    term_formatted = plyr::mapvalues(term, rename_variables %>% pull(var_name), rename_variables %>% pull(var_formatted)),
    term_order = mapvalues(term_formatted, rename_variables %>% pull(var_formatted), rename_variables %>% pull(var_order)) %>% as.numeric(), 
    term_formatted = fct_reorder(term_formatted, rev(term_order)),
    ) %>%
  ggplot(aes(x = estimate, y = term_formatted)) +
  geom_col() +
  geom_errorbar(aes(xmin = conf.low, xmax = conf.high), width = .2) +
  geom_label(aes(label = estimate_formatted), size = 3) +
  labs(
    x = "Effect on Evaluation and 95% Confidence Interval",
    y = ""
    ) +
  theme_classic()


ggsave(filename=paste0("fig5_differences.pdf"), bg = "transparent", height=2.5, width=6)




########################################
### Main Analysis by religious group ###
########################################

# Covariates included in main analysis
standard_covariates <- paste(
  "v_gender",
  "v_coo",
  "v_hobby1",
  "v_hobby2",
  "v_ses",
  "v_city",
  "r_gender",
  "r_edu",
  "r_age",
  "same_country",
  "v_gender * r_gender",
  sep = "+")


# Models separately estimated by religious group and religiosity (all five groups)

all_results_interact <- data_prep_group %>%
  nest(- r_relig_role) %>%
  mutate(
    res = map(data, ~lmer(
    data = .,
    formula = paste0(
      "value~",
      "v_religion*v_religiosity_role", "+",
      standard_covariates,
      "+ (1|antwortid)")
  )),
  res2 = map(res, tidy, conf.int = TRUE),
  res3 = map(res, predict_response, terms = c("v_religion", "v_religiosity_role"), margin = "marginalmeans", rg.limit = 3000000),
  res3 = map(res3, as_tibble),
  )


### Secular/non-religious respondents (Figure 6) ###

# Effect estimates of religion and religiosity

all_results_interact_effects <- all_results_interact %>%
  unnest(res2) %>%
  filter(r_relig_role %in% c("Religious Nones", "Secular Christians", "Secular Muslims")) %>%
  filter(grepl("v_religion", term) | grepl("v_religiosity_role", term)) %>%
  mutate(
    term = str_replace(term, "v_religion", ""),
    term = str_replace(term, "v_religiosity_role", ""),
    term = str_replace(term, ":", " x "),
    term = case_when(
      term == "High Religiosity"~"High Religiosity (Ref.: Low Religiosity)",
      term == "Muslim"~"Muslim (Ref.: Christian)",
      term == "Muslim x High Religiosity"~"Muslim x High Religiosity"
      ),
    estimate_round = prettyNum(round(estimate, 2), nsmall = 2),
    r_relig_role = fct_relevel(r_relig_role, "Religious Nones", "Secular Muslims", "Secular Christians")
    )


all_results_interact_effects %>%
  mutate(term = paste0("Profile: ", term)) %>%
  ggplot(aes(y = r_relig_role, x = estimate)) +
  geom_vline(aes(xintercept = 0), color = "grey", linetype = "dashed") +
  geom_point(position = position_dodge(width = .9)) +
  geom_errorbar(aes(xmin = conf.low, xmax = conf.high), , position = position_dodge(width = .9), width = .2) +
  geom_label(aes(label = estimate_round), position = position_dodge(width = .9), hjust = .5, size = 3) +
  labs(
    x = "Estimate and 95% Confidence Interval",
    y = "Respondents             Respondents             Respondents\n",
    color = ""
    ) +
  facet_wrap(~term, ncol = 1) +
  theme_classic() +
  theme(
    legend.position = "off", 
    axis.title.y = element_text(size = 9)
  ) 

ggsave(filename=paste0("fig6a_secular_effects.pdf"), bg = "transparent", height=4, width=6)


all_results_interact_effects %>%
   mutate(
    t = estimate/std.error,
    p = 2*(1-pnorm(abs(t))),
    star = case_when(
      p < .001~"***",
      p < .01~"**",
      p < .05~"*",
      p < .1~"+",
      TRUE~""
    ),    
    estimate_form = prettyNum(round(estimate, 2), nsmall = 2) %>% paste0(star),
    se_form = paste0("(", prettyNum(round(std.error, 2), nsmall = 2), ")"),
    ) %>%
  select(r_relig_role, term, estimate_form, se_form)  %>%
  pivot_wider(
    names_from = "r_relig_role",
    values_from = c(estimate_form, se_form)
  ) %>%
  select(term, `estimate_form_Secular Christians`, `se_form_Secular Christians`, `estimate_form_Secular Muslims`, `se_form_Secular Muslims`, `estimate_form_Religious Nones`, `se_form_Religious Nones`) %>%
  stargazer::stargazer(summary = FALSE, type = "html", out = "secular_table.html", digits = 2, digits.extra = 0)



# Predictions by religion and religiosity

all_results_interact %>%
  unnest(res3) %>%
  filter(r_relig_role %in% c("Religious Nones", "Secular Christians", "Secular Muslims")) %>%
  mutate(r_relig_role = paste0("Respondents:\n", r_relig_role)) %>%
  mutate(
    v_religion = ifelse(grepl("Christ", x), "Christian", "Muslim"),
    v_religiosity = ifelse(grepl("Low Religiosity", group), "Secular", "Religious"),
    image = case_when(
      v_religion == "Christian" & v_religiosity == "Religious"~"icons/christ_religious_icon.png",
      v_religion == "Christian" & v_religiosity == "Secular"~"icons/christ_secular_icon.png",
      v_religion == "Muslim" & v_religiosity == "Religious"~"icons/mus_religious_icon.png",
      v_religion == "Muslim" & v_religiosity == "Secular"~"icons/mus_secular_icon.png"
      ),
    round_predicted = prettyNum(round(predicted, 2), nsmall = 2),
    r_relig_role = fct_relevel(r_relig_role, "Respondents:\nSecular Christians", "Respondents:\nSecular Muslims")
    ) %>%
  group_by(r_relig_role, v_religion) %>%
  mutate(max_this = ifelse(predicted == max(predicted), TRUE, FALSE)) %>%
  ggplot(aes(x = v_religion, y = predicted, group = v_religiosity)) +
  geom_path(aes(group = v_religion), color = "black", position = position_dodge(width = 1)) +
  geom_image(aes(image = image), size = .07) +
  geom_text(aes(label = round_predicted, vjust = ifelse(max_this == TRUE, -1.8, 2.6)), size = 3) +
  facet_grid(~r_relig_role) +
  labs(
    x = "Profile Religion",
    y = "Predicted Evaluation"
    ) +
  lims(
    y = c(5.5, 9)
    ) +
  theme_classic()

ggsave(filename=paste0("fig6b_secular_predict.pdf"), bg = "transparent", height=4, width=5)




### Religious respondents (Figure 7) ###

# Effect estimates of religion and religiosity 

# In-group as reference category
all_results_interact_out <- data_prep_group %>%
  filter(r_relig_role %in% c("Religious Christians", "Religious Muslims")) %>%
  mutate(v_religion_out = ifelse(r_relig_role == "Religious Christians" & v_religion == "Christ" | r_relig_role == "Religious Muslims" & v_religion == "Muslim", 0, 1)) %>%
  nest(- r_relig_role) %>%
  mutate(
    res = map(data, ~lmer(
    data = .,
    formula = paste0(
      "value~",
      "v_religion_out*v_religiosity_role", "+",
      standard_covariates,
      "+ (1|antwortid)")
  )),
  res2 = map(res, tidy, conf.int = TRUE),
  res3 = map(res, predict_response, terms = c("v_religion_out", "v_religiosity_role"), margin = "marginalmeans", rg.limit = 3000000),
  res3 = map(res3, as_tibble),
  )

# Out-group as reference category
all_results_interact_in <- data_prep_group %>%
  filter(r_relig_role %in% c("Religious Christians", "Religious Muslims")) %>%
  mutate(v_religion_in = ifelse(r_relig_role == "Religious Christians" & v_religion == "Christ" | r_relig_role == "Religious Muslims" & v_religion == "Muslim", 1, 0)) %>%
  nest(- r_relig_role) %>%
  mutate(
    res = map(data, ~lmer(
    data = .,
    formula = paste0(
      "value~",
      "v_religion_in*v_religiosity_role", "+",
      standard_covariates,
      "+ (1|antwortid)")
  )),
  res2 = map(res, tidy, conf.int = TRUE),
  res3 = map(res, predict_response, terms = c("v_religion_in", "v_religiosity_role"), margin = "marginalmeans", rg.limit = 3000000),
  res3 = map(res3, as_tibble),
  )


# Combine estimates with different reference categories
all_results_interact_inout <- all_results_interact_out %>%
  unnest(res2) %>% filter(term == "v_religiosity_roleHigh Religiosity") %>%
  mutate(term_form = "High Religiosity In-Group (Ref.: Low Religiosity In-Group)") %>%
bind_rows(
all_results_interact_in %>%
  unnest(res2) %>% filter(term == "v_religiosity_roleHigh Religiosity") %>%
  mutate(term_form = "High Religiosity Out-Group (Ref.: Low Religiosity Out-Group)")
) %>%
bind_rows(
all_results_interact_in %>%
  unnest(res2) %>% filter(term == "v_religion_in") %>%
  mutate(term_form = "In-Group with Low Religiosity (Ref.: Out-Group with Low Religiosity)")
) %>%
  mutate(
    estimate_round = prettyNum(round(estimate, 2), nsmall = 2),
    r_relig_role = fct_relevel(r_relig_role, "Religious Muslims", "Religious Christians"),
    term_form = fct_relevel(term_form, "In-Group with Low Religiosity (Ref.: Out-Group with Low Religiosity)", "High Religiosity In-Group (Ref.: Low Religiosity In-Group)")
)    



all_results_interact_inout %>%
  mutate(
    term_form = paste0("Profile: ", term_form),
    term_form = fct_relevel(term_form, "Profile: In-Group with Low Religiosity (Ref.: Out-Group with Low Religiosity)", "Profile: High Religiosity In-Group (Ref.: Low Religiosity In-Group)")
    ) %>%
  ggplot(aes(y = r_relig_role, x = estimate)) +
  geom_vline(aes(xintercept = 0), color = "grey", linetype = "dashed") +
  geom_point(position = position_dodge(width = .9)) +
  geom_errorbar(aes(xmin = conf.low, xmax = conf.high), , position = position_dodge(width = .9), width = .2) +
  geom_label(aes(label = estimate_round), position = position_dodge(width = .9), hjust = .5, size = 3) +
  labs(
    x = "Estimate and 95% Confidence Interval",
    y = "Respondents             Respondents             Respondents\n",
    color = ""
    ) +
  facet_wrap(~term_form, ncol = 1) +
  theme_classic() +
  theme(
    axis.title.y = element_text(size = 9),
    legend.position = "off", 
  ) 

ggsave(filename=paste0("fig7a_religious_effects.pdf"), bg = "transparent", height=4, width=6)




# Predictions by religion and religiosity

## For religious Muslims, predictions for secular and religious Christians overlap; adjusted figure below
all_results_interact %>%
  unnest(res3) %>%
  filter(r_relig_role %in% c("Religious Christians", "Religious Muslims")) %>%
  mutate(
    v_religion = ifelse(grepl("Christ", x), "Christian", "Muslim"),
    v_religiosity = ifelse(grepl("Low Religiosity", group), "Secular", "Religious"),
    image = case_when(
      v_religion == "Christian" & v_religiosity == "Religious"~"icons/christ_religious_icon.png",
      v_religion == "Christian" & v_religiosity == "Secular"~"icons/christ_secular_icon.png",
      v_religion == "Muslim" & v_religiosity == "Religious"~"icons/mus_religious_icon.png",
      v_religion == "Muslim" & v_religiosity == "Secular"~"icons/mus_secular_icon.png"
      ),
    round_predicted = prettyNum(round(predicted, 2), nsmall = 2),
    r_relig_role = fct_relevel(r_relig_role, "Religious Christians", "Religious Muslims")
    ) %>%
  group_by(r_relig_role, v_religion) %>%
  mutate(max_this = ifelse(predicted == max(predicted), TRUE, FALSE)) %>%
  mutate(
        r_relig_role = paste0("Respondents:\n", r_relig_role),
        r_relig_role = fct_relevel(r_relig_role, "Respondents:\nReligious Christians", "Respondents:\nReligious Muslims")
    ) %>% 
  ggplot(aes(x = v_religion, y = predicted, group = v_religiosity)) +
  geom_path(aes(group = v_religion), color = "black", position = position_dodge(width = 1)) +
  geom_image(aes(image = image), size = .07) +
  geom_text(aes(label = round_predicted, vjust = ifelse(max_this == TRUE, -1.8, 2.6)), size = 3) +
  facet_grid(~r_relig_role) +
  labs(
    x = "Profile Religion",
    y = "Predicted Evaluation"
    ) +
  lims(
    y = c(5.5, 9.0)
    ) +
  theme_classic()



# For adjusted figure, add data for secular/religious Christians
# separately and jitter

add_image <- tibble(
  r_relig_role = c("Religious Muslims", "Religious Muslims"),
  v_religion = c(1.1, .9),
  predicted = c(7.32, 7.33),
  v_religiosity = c("Secular", "Religious"),
  image = c("icons/christ_secular_icon.png", "icons/christ_religious_icon.png")
  )


add_text <- tibble(
  r_relig_role = c("Religious Muslims", "Religious Muslims"),
  v_religion = c(1.1, .9),
  predicted = c(7.32, 7.33),
  v_religiosity = c("Secular", "Religious"),
  text = c("7.32", "7.33"),
  vjust = c(2.6, -1.8)
  )

all_results_interact %>%
  unnest(res3) %>%
  filter(r_relig_role %in% c("Religious Christians", "Religious Muslims")) %>%
  filter(! (x == "Christ" & r_relig_role == "Religious Muslims")) %>%
  mutate(
    v_religion = ifelse(grepl("Christ", x), "Christian", "Muslim"),
    v_religiosity = ifelse(grepl("Low Religiosity", group), "Secular", "Religious"),
    image = case_when(
      v_religion == "Christian" & v_religiosity == "Religious"~"icons/christ_religious_icon.png",
      v_religion == "Christian" & v_religiosity == "Secular"~"icons/christ_secular_icon.png",
      v_religion == "Muslim" & v_religiosity == "Religious"~"icons/mus_religious_icon.png",
      v_religion == "Muslim" & v_religiosity == "Secular"~"icons/mus_secular_icon.png"
      ),
    round_predicted = prettyNum(round(predicted, 2), nsmall = 2),
    r_relig_role = fct_relevel(r_relig_role, "Religious Christians", "Religious Muslims")
    ) %>%
  group_by(r_relig_role, v_religion) %>%
  mutate(max_this = ifelse(predicted == max(predicted), TRUE, FALSE)) %>%
  mutate(
        r_relig_role = paste0("Respondents:\n", r_relig_role),
        r_relig_role = fct_relevel(r_relig_role, "Respondents:\nReligious Christians", "Respondents:\nReligious Muslims")
    ) %>% 
  ggplot(aes(x = v_religion, y = predicted, group = v_religiosity)) +
  geom_path(aes(group = v_religion), color = "black", position = position_dodge(width = 1)) +
  geom_image(aes(image = image), size = .07) +
  geom_image(aes(image = image), data = add_image %>% mutate(r_relig_role = paste0("Respondents:\n", r_relig_role)), size = .07) +
  geom_text(aes(label = round_predicted, vjust = ifelse(max_this == TRUE, -1.8, 2.6)), size = 3) +
  geom_text(aes(label = text, vjust = vjust), data = add_text %>% mutate(r_relig_role = paste0("Respondents:\n", r_relig_role)), size = 3) +
  facet_grid(~r_relig_role) +
  labs(
    x = "Profile Religion",
    y = "Predicted Evaluation"
    ) +
  lims(
    y = c(5.5, 9.0)
    ) +
  theme_classic()

ggsave(filename=paste0("fig7b_religious_predictions.pdf"), bg = "transparent", height=4, width=3.5)




all_results_interact_inout %>%
   mutate(
    t = estimate/std.error,
    p = 2*(1-pnorm(abs(t))),
    star = case_when(
      p < .001~"***",
      p < .01~"**",
      p < .05~"*",
      p < .1~"+",
      TRUE~""
    ),    
    estimate_form = prettyNum(round(estimate, 2), nsmall = 2) %>% paste0(star),
    se_form = paste0("(", prettyNum(round(std.error, 2), nsmall = 2), ")"),
    ) %>%
  select(r_relig_role, term_form, estimate_form, se_form)  %>%
  pivot_wider(
    names_from = "r_relig_role",
    values_from = c(estimate_form, se_form)
  ) %>%
  select(term_form, `estimate_form_Religious Christians`, `se_form_Religious Christians`, `estimate_form_Religious Muslims`, `se_form_Religious Muslims`) %>%
  mutate(term_form = as.character(term_form)) %>%
  stargazer::stargazer(summary = FALSE, type = "html", out = "religious_table.html", digits = 2, digits.extra = 0)




### Table of predicted evaluations and comparisons along one axis (Table 2)

column_order <- c(
  "Religious Christian",
  "Secular Christian",
  "Secular Muslim",
  "Religious Muslim"
)

row_order <- c(
  "Religious Christian",
  "Secular Christian",
  "Religious Nones",
  "Secular Muslim",
  "Religious Muslim"
)


all_results_interact %>%
  unnest(res3) %>%
  mutate(
    r_relig_role = as.character(r_relig_role),
    r_relig_role = str_remove(r_relig_role, "^Respondents:\\s*"),
    r_relig_role = str_replace(r_relig_role, "Christians$", "Christian"),
    r_relig_role = str_replace(r_relig_role, "Muslims$", "Muslim"),
    r_relig_role = factor(r_relig_role, levels = row_order),
    v_religion = if_else(grepl("Christ", x), "Christian", "Muslim"),
    v_religiosity = if_else(
      grepl("Low Religiosity", group), "Secular", "Religious"
    )
  ) %>%
  select(r_relig_role, v_religion, v_religiosity, predicted) %>%
  pivot_wider(
    names_from = c(v_religiosity, v_religion),
    values_from = predicted,
    names_glue = "{v_religiosity} {v_religion}"
  ) %>%
  arrange(r_relig_role) %>%
  select(r_relig_role, all_of(column_order)) %>%
  mutate(
    across(all_of(column_order), ~ round(.x, 2)),
    r_relig_role = as.character(r_relig_role)
    ) %>%
  stargazer::stargazer(summary = FALSE, type = "html", out = "table2_evaluations_axis.html", digits = 2, digits.extra = 0)



########################################################
### Aggregate vs. differentiated analysis (Figure 8) ###
########################################################

# Fully differentiated analysis
results_ego_rel_relig <- data_prep_group %>%
  nest(- c(r_relig_role)) %>%
  mutate(
    res = map(data, ~lmer(
    data = .,
    formula = paste0(
      "value~",
      "v_relig_role", "+",
      standard_covariates,
      "+ (1|antwortid)")
  )),
  res2 = map(res, tidy, conf.int = TRUE),
  res3 = map(res, predict_response, terms = "v_relig_role", margin = "marginalmeans", rg.limit = 3000000),
  res3 = map(res3, as_tibble)
  )


# Analysis differentiated by alter, but not ego religiosity
results_ego_rel <- data_prep_group %>%
  mutate(
    r_relig_role = case_when(
      r_relig_role == "Religious Nones"~"Religious Nones",
      r_relig_role %in% c("Secular Christians", "Religious Christians")~"Christians",
      r_relig_role %in% c("Secular Muslims", "Religious Muslims")~"Muslims"
      )
    ) %>%
  nest(- c(r_relig_role)) %>%
  mutate(
    res = map(data, ~lmer(
    data = .,
    formula = paste0(
      "value~",
      "v_relig_role", "+",
      standard_covariates,
      "+ (1|antwortid)")
  )),
  res2 = map(res, tidy, conf.int = TRUE),
  res3 = map(res, predict_response, terms = "v_relig_role", margin = "marginalmeans", rg.limit = 3000000),
  res3 = map(res3, as_tibble)
  )


# Results from differentiated analysis
differentiated <- results_ego_rel_relig %>% unnest(res3) %>%
  mutate(
    religiosity = ifelse(grepl("Religious", x), "Religious", "Secular"),
    religion = ifelse(grepl("Muslim", x), "Muslim", "Christian")
    ) %>%
  select(r_relig_role, predicted, religiosity, religion)


# Aggregating by alter's religiosity, weighting with the prevalence of 
# alters' low religiosity among Muslims (34%) and Christians (80%)
alters_religiosity_aggregated <- results_ego_rel_relig %>% unnest(res3) %>%
  mutate(
    religiosity = ifelse(grepl("Religious", x), "Religious", "Secular"),
    religion = ifelse(grepl("Muslim", x), "Muslim", "Christian")
    ) %>%
  select(r_relig_role, predicted, religiosity, religion) %>%
  pivot_wider(
    names_from = "religiosity",
    values_from = "predicted"
    ) %>%
  mutate(
    sample_secular = ifelse(religion == "Muslim", .34, .8),
    predicted = sample_secular * Secular + (1-sample_secular) * Religious,
    religiosity = "aggregate"
    ) %>%
  select(-c(Secular, Religious, sample_secular))


# Results from analysis aggregated by ego's religiosity
ego_aggregated <- results_ego_rel %>% unnest(res3) %>%
  mutate(
    religiosity = ifelse(grepl("Religious", x), "Religious", "Secular"),
    religion = ifelse(grepl("Muslim", x), "Muslim", "Christian")
    ) %>%
  select(r_relig_role, predicted, religiosity, religion)


# Aggregating by ego's and alter's religiosity, weighting with the prevalence of 
# alters' low religiosity among Muslims (34%) and Christians (80%)
all_aggregated <- results_ego_rel %>% unnest(res3) %>%
  mutate(
    religiosity = ifelse(grepl("Religious", x), "Religious", "Secular"),
    religion = ifelse(grepl("Muslim", x), "Muslim", "Christian")
    ) %>%
  select(r_relig_role, predicted, religiosity, religion) %>%
  pivot_wider(
    names_from = "religiosity",
    values_from = "predicted"
    ) %>%
  mutate(
    sample_secular = ifelse(religion == "Muslim", .34, .8),
    predicted = sample_secular * Secular + (1-sample_secular) * Religious,
  religiosity = "aggregate"
  ) %>%
  select(-c(Secular, Religious, sample_secular))



### Prepare data for plot
data_plot_full <- differentiated %>%
  bind_rows(alters_religiosity_aggregated) %>%
  bind_rows(ego_aggregated %>% filter(r_relig_role != "Religious Nones")) %>%
  bind_rows(all_aggregated %>% filter(r_relig_role != "Religious Nones")) %>%
  mutate(
    r_relig_role = case_when(
         r_relig_role == "Christians"~"All Christians",
         r_relig_role == "Secular Christians"~"Secular Christians",
         r_relig_role == "Religious Christians"~"Religious Christians",
         r_relig_role == "Muslims"~"All Muslims",
         r_relig_role == "Secular Muslims"~"Secular Muslims",
         r_relig_role == "Religious Muslims"~"Religious Muslims",
         r_relig_role == "Religious Nones"~"Religious Nones"  
      ) %>% fct_relevel("All Christians", "Secular Christians", "Religious Christians", "All Muslims", "Secular Muslims", "Religious Muslims", "Religious Nones"),
    religiosity = fct_relevel(religiosity, "aggregate", "Secular", "Religious"),
    image = case_when(
      religiosity == "Religious" & religion == "Christian"~"icons/christ_religious_icon.png",
      religiosity == "Religious" & religion == "Muslim"~"icons/mus_religious_icon.png",
      religiosity == "Secular" & religion == "Christian"~"icons/christ_secular_icon.png",
      religiosity == "Secular" & religion == "Muslim"~"icons/mus_secular_icon.png",
      religiosity == "aggregate" & religion == "Christian"~"icons/christ_undiff_icon.png",
      religiosity == "aggregate" & religion == "Muslim"~"icons/mus_undiff_icon.png"
      ),
    type = case_when(
      grepl("Christian", r_relig_role)~"Respondents: Christians",
      grepl("Muslim", r_relig_role)~"Respondents: Muslims",
      r_relig_role == "Religious Nones"~"Religious Nones"
      ) %>% fct_relevel("Religious Nones", "Respondents: Christians", "Respondents: Muslims")
    ) 



plot_none <- data_plot_full %>%
  filter(type == "Religious Nones") %>%
  ggplot(aes(x = religion, y = predicted, group = religion)) +
  geom_path(position = position_dodge(.2), color = "black") +
  geom_image(aes(image = image), position = position_dodge(.2), size = .07) +
  facet_nested(~type, scales = "free_y") +
  labs(
    y = "Predicted Evaluations",
    x = "Profile Religion",
    title = "A: Respondents:\nReligious Nones"
    ) +
  lims(y = c(5, 8)) +
  theme_classic() +
  theme(plot.title = element_text(size = 12))



# For adjusted figure for Christians, add data separately for overlaps and jitter

add_image <- tibble(
  type = c("Respondents: Christians", "Respondents: Christians", "Respondents: Christians", "Respondents: Christians"),
  r_relig_role = c("All Christians", "Religious Christians", "Religious Christians", "Religious Christians"),
  religion = c(1.3, 1.3, 1.7, 2.3),
  predicted = c(7.54, 7.93, 7.51, 7.26),
  religiosity = c("Secular", "Secular", "Secular", "Religious"),
  image = c("icons/christ_secular_icon.png", "icons/christ_secular_icon.png", "icons/mus_secular_icon.png", "icons/mus_religious_icon.png")
  ) %>% mutate(r_relig_role = fct_relevel(r_relig_role, "All Christians", "Secular Christians"))


plot_christians <- data_plot_full %>%
  filter(type == "Respondents: Christians") %>%
  filter(!(r_relig_role == "All Christians" & religiosity == "Secular" & religion == "Christian")) %>%
  filter(!(r_relig_role == "Religious Christians" & religiosity == "Secular" & religion == "Christian")) %>%
  filter(!(r_relig_role == "Religious Christians" & religion == "Muslim" & religiosity != "aggregate")) %>%
  ggplot(aes(x = religion, y = predicted, group = religion)) +
  geom_path(position = position_dodge(.2), color = "black") +
  geom_image(aes(image = image), position = position_dodge(.2), size = .07, data = add_image) +
  geom_image(aes(image = image), position = position_dodge(.2), size = .07) +
  facet_nested(~r_relig_role, scales = "free_y") +
  labs(
    y = "",
    x = "Profile Religion",
    title = "B: Respondents: Christians"

    ) +  
  lims(y = c(6, 9)) +
  theme_classic() +
  theme(plot.title = element_text(size = 12))


plot_christians


# For adjusted figure for Muslims, add data separately for overlaps and jitter

add_image <- tibble(
  type = c("Respondents: Muslims", "Respondents: Muslims", "Respondents: Muslims"),
  r_relig_role = c("All Muslims", "Religious Muslims", "Religious Muslims"),
  religion = c(1.3, 1.3, 0.7),
  predicted = c(7.55, 7.32, 7.33),
  religiosity = c("Secular", "Secular", "Religious"),
  image = c("icons/christ_secular_icon.png", "icons/christ_secular_icon.png", "icons/christ_religious_icon.png")
  ) %>% mutate(r_relig_role = fct_relevel(r_relig_role, "All Muslims", "Secular Muslims"))


plot_muslims <- data_plot_full %>%
  filter(type == "Respondents: Muslims") %>%
  filter(!(r_relig_role == "All Muslims" & religiosity == "Secular" & religion == "Christian")) %>%
  filter(!(r_relig_role == "Religious Muslims" & religiosity == "Secular" & religion == "Christian")) %>%
  filter(!(r_relig_role == "Religious Muslims" & religiosity == "Religious" & religion == "Christian")) %>%
  ggplot(aes(x = religion, y = predicted, group = religion)) +
  geom_path(position = position_dodge(.2), color = "black") +
  geom_image(aes(image = image), position = position_dodge(.2), size = .07, data = add_image) +
  geom_image(aes(image = image), position = position_dodge(.2), size = .07) +
  scale_y_continuous(breaks = c(7, 8, 9), limits = c(6.8, 9)) +
  labs(
    y = "",
    x = "Profile Religion",
    title = "C: Respondents: Muslims"
    ) +
  facet_nested(~r_relig_role, scales = "free_y") +
  theme_classic() +
  theme(plot.title = element_text(size = 12))

plot_muslims


plot_none + plot_christians + plot_muslims + plot_layout(widths = c(1, 3, 3))

ggsave(filename=paste0("fig8_aggregate_predictions.pdf"), bg = "transparent", height=5, width=10)
ggsave(filename=paste0("fig8_aggregate_predictions.png"), bg = "transparent", height=5, width=10)




##################################
##### Supplementary Material #####
##################################


##### Full model results (Supplementary Material C) ######

names_formatted <- tribble(
  ~name, ~name_formatted, ~order,
"(Intercept)", "Intercept", 1,
"r_age",  "Age", 19,
"r_eduHauptschul-, Foerderschul- oder kein Abschluss", "Lower sec. education", 20,
"r_eduMittlere Reife", "Intermediate sec. education", 21,
"r_edukeine Angabe/nicht kodierbar", "No info on sec. education", 22,
"r_genderfemale", "Female", 18,
"same_countrysame",  "Same country of origin", 23,
"sd__(Intercept)",  "SD Respondent", 25,
"sd__Observation", "SD Profile", 26,
"v_cooBosnia", "Profile country of origin: Bosnia", 5,
"v_cooLebanon", "Profile country of origin: Lebanon", 6,
"v_cooTurkey", "Profile country of origin: Turkey", 7,
"v_genderfemale", "Profile gender: female", 8,
"v_genderfemale:r_genderfemale", "Respondent gender x profile gender", 24,
"v_hobby1macht gern Sport",  "Hobby: sports", 14,
"v_hobby1trifft sich gern mit Freunden", "Hobby: meet friends", 15,
"v_hobby2und liest gern.", "Hobby: reads", 16,
"v_hobby2und schaut gern Serien und Filme.",  "Hobby: watches T.V. series and films", 17,
"v_religionMuslim",  "Profile religion: Muslim", 2,
"v_religionMuslim:v_religiosity_roleHigh Religiosity", "Profile Muslim x Religiosity high", 4,
"v_religiosity_roleHigh Religiosity",  "Profile religiosity: high", 3,
"v_sesArzt.", "Profile occupation: MD", 9,
"v_sesBauarbeiter.", "Profile occupation: construction worker", 10,
"v_sesElektriker.",  "Profile occupation: electrician", 11,
"v_sesHausmeister.",  "Profile occupation: janitor", 12,
"v_sesSozialarbeiter.",  "Profile occupation: social worker", 13
)



all_results_interact %>%
  unnest(res2) %>%
  filter(!grepl("v_city", term)) %>%
  select(r_relig_role, term, estimate, std.error) %>%
  mutate(
    t = estimate/std.error,
    p = 2*(1-pnorm(abs(t))),
    star = case_when(
      p < .001~"***",
      p < .01~"**",
      p < .05~"*",
      p < .1~"+",
      TRUE~""
    ),
    term_order = mapvalues(term, names_formatted %>% pull(name), names_formatted %>% pull(order)) %>% as.numeric(),
    term_form = mapvalues(term, names_formatted %>% pull(name), names_formatted %>% pull(name_formatted)),
    term_form = fct_reorder(term_form, term_order),
    estimate_form = prettyNum(round(estimate, 2), nsmall = 2) %>% paste0(star),
    se_form = paste0("(", prettyNum(round(std.error, 2), nsmall = 2), ")"),
    ) %>%
  select(r_relig_role, term_form, term_order, estimate_form, se_form) %>%
  pivot_longer(
    cols = c(estimate_form, se_form)
    ) %>%
  pivot_wider(
    names_from = "r_relig_role",
    values_from = c(value)
  ) %>%
  arrange(term_order) %>%
  select(-term_order) %>%
  mutate(term_form = as.character(term_form)) %>%
  stargazer::stargazer(summary = FALSE, type = "html", out = "table_s1_main_models.html", digits = 2, digits.extra = 0)





##### Robustness Checks: Alternative Operationalizations of Religiosity (Supplementary Material A1) ######


data_prep_relig <- data_prep %>%
  mutate(
    r_importance = as.numeric(religion_importance),
    r_pray = as.numeric(religion_pray),
    r_cm = ifelse(r_religion == "Christentum", religion_church, religion_mosque),
    r_meet = as.numeric(r_cm),
    r_relig = ifelse(r_religiosity_role == "High Religiosity", 1, 0)
    ) 


data_prep_relig %>% tabyl(religion_pray, r_pray)
 
### Correlations of indicators of religion

data_prep_relig %>%
  filter(vignette_extract == 1) %>%
  select(r_relig, r_importance) %>%
  cor(use = "pairwise.complete.obs")

data_prep_relig %>%
  filter(vignette_extract == 1) %>%
  select(r_relig, r_pray) %>%
  cor(use = "pairwise.complete.obs")

data_prep_relig %>%
  filter(vignette_extract == 1) %>%
  select(r_relig, r_meet) %>%
  cor(use = "pairwise.complete.obs")



# Prepare alternative binary indicators of religiosity
data_prep_group_relig <- data_prep_relig %>%
  mutate(
    v_relig_role = case_when(
        v_religion == "Muslim" & v_religiosity_role == "Low Religiosity"~"Secular Muslims",
        v_religion == "Muslim" & v_religiosity_role == "High Religiosity"~"Religious Muslims",
        v_religion == "Christ" & v_religiosity_role == "Low Religiosity"~"Secular Christians",
        v_religion == "Christ" & v_religiosity_role == "High Religiosity"~"Religious Christians",
        ) %>% fct_relevel("Secular Muslims", "Religious Muslims", "Secular Christians", "Religious Christians"),
    r_meet_2 = ifelse(r_meet < 4, "Low Religiosity", "High Religiosity"),
    r_meet_1 = ifelse(r_meet < 3, "Low Religiosity", "High Religiosity"),
    r_pray_3 = ifelse(r_pray < 4, "Low Religiosity", "High Religiosity"),
    r_pray_2 = ifelse(r_pray < 3, "Low Religiosity", "High Religiosity"),
    r_imp_2 = ifelse(r_importance < 4, "Low Religiosity", "High Religiosity"),
    r_imp_1 = ifelse(r_importance < 3, "Low Religiosity", "High Religiosity"),
    ) 


# Function to estimate models for different indicators of religiosity
estimate_models <- function(name_var, data_var_in) {

data_var_in <- data_var_in %>%  
  mutate(
    r_relig_role = case_when(
      r_religion == "keiner"~"Religious Nones",
      r_religion == "Islam" & r_religiosity_role == "Low Religiosity"~"Secular Muslims",
      r_religion == "Islam" & r_religiosity_role == "High Religiosity"~"Religious Muslims",
      r_religion == "Christentum" & r_religiosity_role == "Low Religiosity"~"Secular Christians",
      r_religion == "Christentum" & r_religiosity_role == "High Religiosity"~"Religious Christians"
      )
    ) %>%
  filter(!is.na(r_relig_role)) %>%
  filter(r_relig_role != "Religious Nones")


all_results_interact <- data_var_in %>%
  nest(- c(r_relig_role)) %>%
  mutate(
    res = map(data, ~lmer(
    data = .,
    formula = paste0(
      "value~",
      "v_religion*v_religiosity_role", "+",
      standard_covariates,
      "+ (1|antwortid)")
  )),
  res2 = map(res, tidy, conf.int = TRUE),
  res3 = map(res, predict_response, terms = c("v_religion", "v_religiosity_role"), margin = "marginalmeans", rg.limit = 3000000),
  res3 = map(res3, as_tibble),
  res4 = map(res, test_predictions, terms = c("v_religion", "v_religiosity_role")),
  res5 = map(res, test_predictions, terms = c("v_religion", "v_religiosity_role"), test = NULL)
  ) %>%
  mutate(name_var = name_var)

}


# Alternative binary indicators of religiosity
variants_tibble <- tribble(
  ~name_var, ~data_var, ~order,
  "Baseline:\nReligion plays a big role", data_prep_group_relig, 1,
  "Religious meeting place:\nat least once a week", data_prep_group_relig %>% mutate(r_religiosity_role = r_meet_2), 5, 
  "Religious meeting place:\nat least once a month", data_prep_group_relig %>% mutate(r_religiosity_role = r_meet_1), 6,
  "Praying:\nat least once a week", data_prep_group_relig %>% mutate(r_religiosity_role = r_pray_3), 8,
  "Praying:\nat least once a month", data_prep_group_relig %>% mutate(r_religiosity_role = r_pray_2), 9,
  "Importance:\nvery important", data_prep_group_relig %>% mutate(r_religiosity_role = r_imp_2), 2,
  "Importance:\nat least rather important", data_prep_group_relig %>% mutate(r_religiosity_role = r_imp_1), 3,
  )


res_all <- variants_tibble %>% pmap(~estimate_models(..1, ..2))



robustness_cols <- c(
  "#4477AA", # blue
  "#EE6677", # coral
  "#228833", # green
  "#AA3377", # purple
  "#66CCEE", # cyan
  "#CCBB44", # mustard
  "#000000"  # grey
)



res_all %>% map(~unnest(., res2)) %>% 
  bind_rows() %>% 
  ungroup() %>%
  filter(grepl("v_religion", term) | grepl("v_religiosity_role", term)) %>%
  filter(r_relig_role %in% c("Secular Christians", "Secular Muslims", "Religious Christians", "Religious Muslims")) %>%
  mutate(
    relig_high = ifelse(grepl("Religious", r_relig_role), "Respondent: Religious", "Respondent: Secular"),
    muslim = ifelse(grepl("Muslims", r_relig_role), "Respondent: Muslim", "Respondent: Christian"),
    term = str_replace(term, "v_religiosity_role", ""),
    term = str_replace(term, "v_religion", ""),
    term = str_replace(term, ":", " x "),
    term = case_when(
      term == "High Religiosity"~"Profile: High Religiosity\n(Ref.: Low Religiosity)",
      term == "Muslim"~"Profile: Muslim\n(Ref.: Christian)",
      term == "Muslim x High Religiosity"~"Profile:\nMuslim x High Religiosity"
      ),
    estimate_round = prettyNum(round(estimate, 2), nsmall = 2),
    r_relig_role = fct_relevel(r_relig_role, "Religious Nones", "Secular Muslims", "Secular Christians"),
    name_order = mapvalues(name_var, variants_tibble %>% pull(name_var), variants_tibble %>% pull(order)) %>% as.numeric(),
    name_var = fct_reorder(name_var, name_order) %>% fct_rev(),
    term = fct_relevel(term, "Profile:\nMuslim x High Religiosity", "Profile: Muslim\n(Ref.: Christian)"),
    relig_high = fct_relevel(relig_high, "Respondent: Secular")
    ) %>%
  ggplot(aes(y = term, x = estimate, color = name_var)) +
  geom_vline(aes(xintercept = 0), color = "grey", linetype = "dashed") +
  geom_point(position = position_dodge(width = .9)) +
  geom_errorbar(aes(xmin = conf.low, xmax = conf.high), , position = position_dodge(width = .9), width = .2) +
  geom_hline(aes(yintercept = 1.5), linetype = "dashed", color = "grey") +
  geom_hline(aes(yintercept = 2.5), linetype = "dashed", color = "grey") +
  scale_color_manual(values = robustness_cols, guide = guide_legend(reverse = TRUE)) +
  guides(color = guide_legend(ncol = 3, reverse = TRUE)) +
  labs(
    x = "Estimate and 95% Confidence Interval",
    y = "",
    color = "Indicator of religious\nrather than secular"
    ) +
  facet_nested(~relig_high+muslim, scales = "free_x") +
  theme_classic() +
  theme(legend.position = "bottom")


ggsave(filename=paste0("fig_s1_robustness_religiosity.pdf"), bg = "transparent", height=5, width=10)



##### Robustness Checks: Alternative Operationalizations of Evaluations (Supplementary Material A2) ######

# Alternative indicators of evaluations
variants_tibble <- tribble(
  ~name_var, ~data_var, ~order,
  "Baseline", data_prep_group_relig, 1,
  "higher than 7 vs. lower", data_prep_group_relig %>% mutate(value = ifelse(value > 7, 1, 0)), 2,
  "higher than 5 vs. lower", data_prep_group_relig %>% mutate(value = ifelse(value > 5, 1, 0)), 3,
  "higher than 3 vs. lower", data_prep_group_relig %>% mutate(value = ifelse(value > 3, 1, 0)), 4,
  "excluding any evaluation of 3 or lower", data_prep_group_relig %>% filter(value >= 4), 5,
  )


# Function to estimate models for different indicators of evaluations
estimate_models <- function(name_var, data_var_in) {

data_var_in <- data_var_in %>%  
  mutate(
    r_relig_role = case_when(
      r_religion == "keiner"~"Religious Nones",
      r_religion == "Islam" & r_religiosity_role == "Low Religiosity"~"Secular Muslims",
      r_religion == "Islam" & r_religiosity_role == "High Religiosity"~"Religious Muslims",
      r_religion == "Christentum" & r_religiosity_role == "Low Religiosity"~"Secular Christians",
      r_religion == "Christentum" & r_religiosity_role == "High Religiosity"~"Religious Christians"
      )
    ) %>%
  filter(!is.na(r_relig_role)) 


all_results_interact <- data_var_in %>%
  nest(- c(r_relig_role)) %>%
  mutate(
    res = map(data, ~lmer(
    data = .,
    formula = paste0(
      "value~",
      "v_religion*v_religiosity_role", "+",
      standard_covariates,
      "+ (1|antwortid)")
  )),
  res2 = map(res, tidy, conf.int = TRUE),
  res3 = map(res, predict_response, terms = c("v_religion", "v_religiosity_role"), margin = "marginalmeans", rg.limit = 3000000),
  res3 = map(res3, as_tibble),
  res4 = map(res, test_predictions, terms = c("v_religion", "v_religiosity_role")),
  res5 = map(res, test_predictions, terms = c("v_religion", "v_religiosity_role"), test = NULL)
  ) %>%
  mutate(name_var = name_var)

}


res_all_operate <- variants_tibble %>% pmap(~estimate_models(..1, ..2))


robustness_cols <- c(
  "#4477AA", # blue
  "#EE6677", # coral
  "#228833", # green
  "#AA3377", # purple
  "#000000"  # grey
)


    
res_all_operate %>% map(~unnest(., res2)) %>% 
  bind_rows() %>% 
  filter(grepl("v_religion", term) | grepl("v_religiosity_role", term)) %>%
  mutate(
    relig_high = case_when(grepl("None", r_relig_role)~"Respondent: Religious None", grepl("Secular", r_relig_role)~"Respondent: Secular", grepl("Religious", r_relig_role)~"Respondent: Religious"),
    muslim = case_when(grepl("None", r_relig_role)~"", grepl("Muslim", r_relig_role)~"Respondent: Muslim", grepl("Christ", r_relig_role)~"Respondent: Christian"),
    term = str_replace(term, "v_religiosity_role", ""),
    term = str_replace(term, "v_religion", ""),
    term = str_replace(term, ":", " x "),
    term = case_when(
      term == "High Religiosity"~"Profile: High Religiosity\n(Ref.: Low Religiosity)",
      term == "Muslim"~"Profile: Muslim\n(Ref.: Christian)",
      term == "Muslim x High Religiosity"~"Profile:\nMuslim x High Religiosity"
      ),
    estimate_norm = ifelse(name_var %in% c("Baseline", "excluding respondents\nwith any evaluation of 3 or lower", "excluding any evaluation of 3 or lower"), estimate/10, estimate),
    conf_low_norm = ifelse(name_var %in% c("Baseline", "excluding respondents\nwith any evaluation of 3 or lower", "excluding any evaluation of 3 or lower"), conf.low/10, conf.low),
    conf_high_norm = ifelse(name_var %in% c("Baseline", "excluding respondents\nwith any evaluation of 3 or lower", "excluding any evaluation of 3 or lower"), conf.high/10, conf.high),
    estimate_round = prettyNum(round(estimate, 2), nsmall = 2),
    r_relig_role = fct_relevel(r_relig_role, "Religious Nones", "Secular Muslims", "Secular Christians"),
    name_order = mapvalues(name_var, variants_tibble %>% pull(name_var), variants_tibble %>% pull(order)) %>% as.numeric(),
    name_var = fct_reorder(name_var, name_order) %>% fct_rev(),
    term = fct_relevel(term, "Profile:\nMuslim x High Religiosity", "Profile: Muslim\n(Ref.: Christian)"),
    relig_high = fct_relevel(relig_high, "Respondent: Secular")
    ) %>%
  ggplot(aes(y = term, x = estimate_norm, color = name_var)) +
  geom_vline(aes(xintercept = 0), color = "grey", linetype = "dashed") +
  geom_point(position = position_dodge(width = .9)) +
  geom_errorbar(aes(xmin = conf_low_norm, xmax = conf_high_norm), , position = position_dodge(width = .9), width = .2) +
  geom_hline(aes(yintercept = 1.5), linetype = "dashed", color = "grey") +
  geom_hline(aes(yintercept = 2.5), linetype = "dashed", color = "grey") +
  scale_color_manual(values = robustness_cols, guide = guide_legend(ncol = 3, reverse = TRUE)) +
  labs(
    x = "Estimate and 95% Confidence Interval",
    y = "",
    color = "Evaluation",
    caption = "Note: Coefficient estimates for baseline and excluded evaluations are divided by 10."
    ) +
  facet_nested(~relig_high+muslim) +
  theme_classic() +
  theme(legend.position = "bottom")


 ggsave(filename=paste0("fig_s2_robustness_eval.pdf"), bg = "transparent", height=5, width=12)




##### Robustness Checks: Vignette subsamples Supplementary Material A3) ######

# Alternative subsamples of vignettes
variants_tibble <- tribble(
  ~name_var, ~data_var, ~order,
  "Baseline", data_prep_group_relig, 1,
  "Vignettes 1-5", data_prep_group_relig %>% filter(order < 6), 3,
  "Vignettes 6-10", data_prep_group_relig %>% filter(order > 5), 4,
  )


res_all_operate <- variants_tibble %>% pmap(~estimate_models(..1, ..2))

robustness_cols <- c(
  "#4477AA", # blue
  "#EE6677", # coral
  "#000000"  # grey
)


res_all_operate %>% map(~unnest(., res2)) %>% 
  bind_rows() %>% 
  filter(grepl("v_religion", term) | grepl("v_religiosity_role", term)) %>%
  mutate(
      relig_high = case_when(grepl("None", r_relig_role)~"Respondent: Religious None", grepl("Secular", r_relig_role)~"Respondent: Secular", grepl("Religious", r_relig_role)~"Respondent: Religious"),
    muslim = case_when(grepl("None", r_relig_role)~"", grepl("Muslim", r_relig_role)~"Respondent: Muslim", grepl("Christ", r_relig_role)~"Respondent: Christian"),
    term = str_replace(term, "v_religiosity_role", ""),
    term = str_replace(term, "v_religion", ""),
    term = str_replace(term, ":", " x "),
    term = case_when(
      term == "High Religiosity"~"Profile: High Religiosity\n(Ref.: Low Religiosity)",
      term == "Muslim"~"Profile: Muslim\n(Ref.: Christian)",
      term == "Muslim x High Religiosity"~"Profile:\nMuslim x High Religiosity"
      ),
    estimate_round = prettyNum(round(estimate, 2), nsmall = 2),
    r_relig_role = fct_relevel(r_relig_role, "Religious Nones", "Secular Muslims", "Secular Christians"),
    name_order = mapvalues(name_var, variants_tibble %>% pull(name_var), variants_tibble %>% pull(order)) %>% as.numeric(),
    name_var = fct_reorder(name_var, name_order) %>% fct_rev(),
    term = fct_relevel(term, "Profile:\nMuslim x High Religiosity", "Profile: Muslim\n(Ref.: Christian)"),
    relig_high = fct_relevel(relig_high, "Respondent: Secular")
    ) %>%
  ggplot(aes(y = term, x = estimate, color = name_var)) +
  geom_vline(aes(xintercept = 0), color = "grey", linetype = "dashed") +
  geom_point(position = position_dodge(width = .9)) +
  geom_errorbar(aes(xmin = conf.low, xmax = conf.high), , position = position_dodge(width = .9), width = .2) +
  geom_hline(aes(yintercept = 1.5), linetype = "dashed", color = "grey") +
  geom_hline(aes(yintercept = 2.5), linetype = "dashed", color = "grey") +
  scale_color_manual(values = robustness_cols, guide = guide_legend(ncol = 3, reverse = TRUE)) +
  labs(
    x = "Estimate and 95% Confidence Interval",
    y = "",
    color = "Vignette Set",
    ) +
  facet_nested(~relig_high+muslim) +
  theme_classic() +
  theme(legend.position = "bottom")

ggsave(filename=paste0("fig_s3_robustness_subsample.pdf"), bg = "transparent", height=4, width=12)

 





