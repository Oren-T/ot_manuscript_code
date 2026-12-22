# Reproduces Table 1 and Figure 1 of "Perceptions of Safety in a Heavily Armed
# America: A Quarter-Century of Change in Attitudes Toward Community Firearms."
#
# Requires two files in the working directory:
#   04552-0001-Data.dta              1999 NFS (ICPSR 4552)
#   NationalFirearms2024_Client.dta  2024 NFS
#
# This script was consolidated from the authors' analysis code with the help of
# generative AI. The underlying source code, the ideas behind the analysis, and
# the validation of this script are the authors' own.

library(tidyverse)
library(haven)
library(srvyr)
library(scales)


south_states <- c("ALABAMA", "ARKANSAS", "DELAWARE", "DISTRICT OF COLUMBIA",
                  "FLORIDA", "GEORGIA", "KENTUCKY", "LOUISIANA", "MARYLAND",
                  "MISSISSIPPI", "NORTH CAROLINA", "OKLAHOMA", "SOUTH CAROLINA",
                  "TENNESSEE", "TEXAS", "VIRGINIA", "WEST VIRGINIA")

svy_99 <- read_dta("04552-0001-Data.dta") |>
  janitor::clean_names() |>
  mutate(across(c(v2a, gender, va4, va9, edu, v118, v119, v120, v122), ~ as_factor(.x)),
         overall = "Overall",
         resp_var = str_to_sentence(v2a) |> fct_recode(Neither = "The same"),
         age = case_when(
           v117 %in% 97:99 ~ NA,
           v117 >= 50 ~ "> 50",
           .default = "< 50"
         ) |> factor(levels = c("< 50", "> 50")),
         gender = str_to_title(gender) |> factor(levels = c("Male", "Female")),
         race = case_when(
           v120 == "WHITE" ~ "White",
           v120 %in% c("DK", "MISSING") ~ NA,
           .default = "Non-White"
         ) |> factor(levels = c("Non-White", "White")),
         community = case_when(
           v118 == "CITY" ~ "Urban",
           v118 == "SUBURB" ~ "Suburban",
           v118 == "RURAL AREA" ~ "Rural"
         ) |> factor(levels = c("Rural", "Suburban", "Urban")),
         region = factor(v122 %in% south_states, labels = c("Non-South", "South")),
         education = case_when(
           edu %in% c("BACHELOR'S DEGREE", "GRADUATE STUDY OR DEGREE") ~ "College",
           edu %in% c("SOME COLLEGE OR ASSOCIATE'S DEGREE", "SOME HIGH SCHOOL OR HIGH SCHOOL GRADUATE") ~ "Less Than College"
         ) |> factor(levels = c("Less Than College", "College")),
         income = case_when(
           v119 %in% c("UNDER $15,000", "$15-$35,000") ~ "Low",
           v119 %in% c("DK/REFUSED", "MISSING") ~ NA,
           .default = "High"
         ) |> factor(levels = c("Low", "High")),
         kids = case_when(
           v116 == 0 ~ "No",
           v116 == 8 ~ NA,
           .default = "Yes"
         ),
         ownership = case_when(
           va9 == "YES" ~ "Personal",
           va4 == "YES" ~ "Household",
           va4 == "NO" ~ "Non-Owner"
         ) |> factor(levels = c("Non-Owner", "Household", "Personal"))) |>
  as_survey() |>
  filter(v2a != "NO OPINION/DK")

svy_24 <- read_dta("NationalFirearms2024_Client.dta") |>
  janitor::clean_names() |>
  filter(qflag == 1) |>
  mutate(overall = "Overall",
         resp_var = as_factor(q4_b_7) |>
           fct_recode(Neither = "Neither more nor less safe"),
         age = factor(ppage >= 50, labels = c("< 50", "> 50")),
         gender = as_factor(ppgender) |> fct_drop(),
         race_full = as_factor(ppethm) |>
           fct_collapse("Other Non-Hispanic (incl 2+ races)" = c("Other, Non-Hispanic", "2+ Races, Non-Hispanic")) |>
           fct_drop(),
         race = factor(ppethm == 1, labels = c("Non-White", "White")),
         community = as_factor(urb_sub_rur) |> fct_relevel("Rural", "Suburban"),
         region = factor(ppreg4 == 3, labels = c("Non-South", "South")),
         education = factor(ppeduc5 >= 4, labels = c("Less Than College", "College")),
         income = factor(ppinc7 >= 5, labels = c("Low", "High")),
         kids = if_else(ppkid017 > 0, "Yes", "No"),
         ownership = case_when(
           q1_1 == 1 ~ "Personal",
           q1_2 == 1 ~ "Household",
           .default = "Non-Owner"
         ) |> factor(levels = c("Non-Owner", "Household", "Personal")),
         party = case_when(
           q4_b_11 %in% 1:2 ~ "Republican",
           q4_b_11 == 3 ~ "Independent",
           q4_b_11 %in% 4:5 ~ "Democrat"
         )) |>
  as_survey(ids = case_id, weights = weight) |>
  filter(resp_var != "Refused") |>
  drop_na(community)


# Subgroup estimates are domain estimates from the full design object
get_demo_res <- function(svy, demo_vec) {
  demo_vec |>
    imap_dfr(~ {
      svy |>
        drop_na(!!as.name(.x)) |>
        group_by(level = !!as.name(.x)) |>
        summarize(n = n(),
                  count = survey_total(vartype = c()),
                  less_safe = survey_mean(resp_var == "Less safe", vartype = c("var"), proportion = TRUE),
                  neither = survey_mean(resp_var == "Neither", vartype = c("var"), proportion = TRUE),
                  more_safe = survey_mean(resp_var == "More safe", vartype = c("var"), proportion = TRUE)) |>
        mutate(demo = .y, level = as.character(level))
    }) |>
    mutate(level = fct_inorder(level))
}

demos <- c("Overall" = "overall", "Age" = "age", "Gender" = "gender",
           "Race (Full)" = "race_full", "Race" = "race", "Community" = "community",
           "Region" = "region", "Education" = "education", "Income" = "income",
           "Kids?" = "kids", "Gun Owner Type" = "ownership", "Political Party" = "party")

res_24 <- get_demo_res(svy_24, demos)
res_99 <- get_demo_res(svy_99, demos[!demos %in% c("race_full", "party")])


# Table 1
res_24 |>
  mutate(less_to_more = less_safe / more_safe) |>
  transmute(demo, level,
            n = comma(n),
            n_weighted = comma(count, accuracy = 1),
            less_safe = percent(less_safe, accuracy = 0.1),
            neither = percent(neither, accuracy = 0.1),
            more_safe = percent(more_safe, accuracy = 0.1),
            less_to_more = number(less_to_more, accuracy = 0.1)) |>
  print(n = Inf, width = Inf)


# Figure 1
inner_join(res_24, res_99, by = c("demo", "level"), suffix = c("_24", "_99")) |>
  mutate(delta_less_safe = less_safe_24 - less_safe_99,
         delta_neither = neither_24 - neither_99,
         delta_more_safe = more_safe_24 - more_safe_99,
         p_less_safe = 2 * pnorm(-abs(delta_less_safe / sqrt(less_safe_var_24 + less_safe_var_99))),
         p_neither = 2 * pnorm(-abs(delta_neither / sqrt(neither_var_24 + neither_var_99))),
         p_more_safe = 2 * pnorm(-abs(delta_more_safe / sqrt(more_safe_var_24 + more_safe_var_99)))) |>
  pivot_longer(c(starts_with("delta_"), starts_with("p_")),
               names_to = c(".value", "resp"), names_pattern = "(delta|p)_(.*)") |>
  mutate(resp = recode(resp, less_safe = "Less Safe", neither = "Neither", more_safe = "More Safe") |>
           factor(levels = c("Less Safe", "Neither", "More Safe")),
         demo = fct_relevel(demo, "Overall")) |>
  ggplot(aes(x = resp, y = fct_rev(level), fill = delta)) +
  geom_tile(color = "white") +
  geom_text(aes(label = sprintf("%+1.0f%%%s", delta * 100, ifelse(p < 0.05, "*", ""))),
            size = 3.5, color = "black") +
  ggforce::facet_col(~ demo, scales = "free_y", space = "free") +
  scale_fill_gradient2(low = "red", mid = "white", high = "steelblue", midpoint = 0,
                       name = expression(Delta ~ "(’99" ~ "\u2192" ~ "’24)"),
                       labels = label_percent(accuracy = 1)) +
  labs(x = NULL, y = NULL) +
  theme_minimal(base_size = 12) +
  theme(axis.text.x = element_text(angle = 45, hjust = 1),
        panel.grid = element_blank(),
        strip.text = ggtext::element_markdown(
          face = "bold", family = "serif", size = 14,
          fill = "grey90",
          padding = margin(2.5, 8, 1.5, 8),
          margin = margin(t = 2, b = 4),
          r = unit(4, "pt")
        ),
        strip.background = element_blank(),
        panel.spacing = unit(0.8, "lines"))
