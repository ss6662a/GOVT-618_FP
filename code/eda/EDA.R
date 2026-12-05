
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

## Decisions by appointing president's party

votes_over_time <- jus |>
  left_join(party_lookup, by = "justice") |>
  mutate(party = if_else(R == 0.5, "Republican", "Democratic")) |>
  group_by(term_year, party) |>
  summarise(
    prop_conservative = mean(jdir),
    n_votes = n(),
    .groups = "drop"
  )

ggplot(votes_over_time,
       aes(x = term_year, y = prop_conservative,
           color = party)) +
  geom_hline(yintercept = 0.5, color = "black", linewidth = 0.3) +
  geom_line(linewidth = 1) +
  scale_color_manual(
    values = c("Democratic" = "steelblue",
               "Republican" = "firebrick")
  ) +
  scale_y_continuous(labels = scales::percent) +
  labs(
    title = "Conservative Voting by Appointing President's Party",
    x = "Supreme Court Term",
    y = "Percentage of Conservative Votes",
    color = "Appointing President's Party"
  ) +
  theme_minimal() +
  theme(legend.position = "bottom")

