
### SCOTUS Data EDA

## Load Libraries and Data
source("00_load_libraries.R")
source("01_load_data.R")

## Data Overview
jus |>
  summarise(
    total_votes = n(),
    total_cases = n_distinct(case),
    total_justices = n_distinct(just),
    total_terms = n_distinct(term),
    first_term = min(term_year),
    last_term = max(term_year)
  )

## Missing Data

missing_summary <- jus_raw |>
  select(direction, decisionDirection, issueArea,
         lcDispositionDirection, certReason,
         caseSource, lcDisagreement,
         petitioner, respondent) |>
  summarise(across(everything(), ~ mean(is.na(.)))) |>
  pivot_longer(
    everything(),
    names_to = "variable",
    values_to = "prop_missing"
  ) |>
  arrange(desc(prop_missing))

missing_summary

ggplot(missing_summary,
       aes(x = prop_missing,
           y = reorder(variable, prop_missing))) +
  geom_col(fill = "steelblue") +
  labs(
    title = "Missing Values in Original Dataset",
    x = "Percentage Missing",
    y = NULL
  )

# Observations Excluded

tibble(
  original_votes = nrow(jus_raw),
  retained_votes = nrow(jus),
  excluded_votes = nrow(jus_raw) - nrow(jus),
  pct_excluded = 100 * (1 - nrow(jus) / nrow(jus_raw))
)

# Exclusions by Issue Area

drop_by_issue <- jus_raw |>
  filter(decisionType %in% c(1, 2, 6, 7)) |>
  group_by(issueArea) |>
  summarise(
    n_votes = n(),
    prop_dropped = mean(!direction %in% c(1, 2)),
    .groups = "drop"
  )

ggplot(drop_by_issue,
       aes(x = prop_dropped,
           y = reorder(factor(issueArea), prop_dropped))) +
  geom_col(fill = "steelblue") +
  labs(
    title = "Uncodable Vote Directions by Issue Area",
    x = "Percentage of Votes Excluded",
    y = "Issue Area"
  )

## Dependent Variable

table(jus$jdir)
prop.table(table(jus$jdir))

ggplot(jus, aes(x = factor(jdir))) +
  geom_bar(fill = "steelblue") +
  scale_x_discrete(labels = c("Liberal", "Conservative")) +
  labs(
    title = "Distribution of Vote Direction",
    x = "Vote Direction",
    y = "Frequency"
  ) +
  theme_minimal()

## Independent Variables 

table(cases$issue_area)
table(cases$lc_dir)
table(cases$cert)
table(cases$src)
table(cases$lc_disagree)
table(cases$pet_grp)
table(cases$resp_grp)
table(jlook$R)

descr::freq(cases$issue_area)
descr::freq(cases$lc_dir)
descr::freq(cases$cert)
descr::freq(cases$src)
descr::freq(cases$lc_disagree)
descr::freq(cases$pet_grp)
descr::freq(cases$resp_grp)
descr::freq(jlook$R)

cases |>
  select(issue_area, lc_dir, cert, src,
         lc_disagree, pet_grp, resp_grp) |>
  mutate(across(everything(), as.character)) |>
  pivot_longer(everything(),
               names_to = "variable",
               values_to = "category") |>
  ggplot(aes(x = category)) +
  geom_bar(fill = "steelblue") +
  facet_wrap(~ variable, scales = "free") +
  labs(
    title = "Distribution of Independent Variables",
    x = NULL,
    y = "Frequency"
  ) +
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))

## Cross tabs and bivariate analysis

prop.table(table(jus$issue_area, jus$jdir), margin = 1)
prop.table(table(jus$lc_dir, jus$jdir), margin = 1)
prop.table(table(jus$cert, jus$jdir), margin = 1)
prop.table(table(jus$src, jus$jdir), margin = 1)
prop.table(table(jus$lc_disagree, jus$jdir), margin = 1)
prop.table(table(jus$pet_grp, jus$jdir), margin = 1)
prop.table(table(jus$resp_grp, jus$jdir), margin = 1)

ggplot(jus, aes(x = issue_area, fill = factor(jdir))) +
  geom_bar(position = "fill") +
  scale_y_continuous(labels = scales::percent) +
  scale_fill_manual(
    values = c("steelblue", "firebrick"),
    labels = c("Liberal", "Conservative")
  ) +
  labs(
    title = "Vote Direction by Issue Area",
    x = "Issue Area",
    y = "Percentage of Votes",
    fill = "Vote Direction"
  ) +
  theme_minimal()

