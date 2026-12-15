# Has NFL Fourth-Down Decision-Making Caught Up to the Analytics?
# Ranbeer Rai, Ahantya Sharma, Alex Arroyo, Iman Malik
# code for all the tables, tests and plots in our final report

library(tidyverse)
library(nflreadr)
library(nfl4th)
library(sandwich)
library(lmtest)

seasons <- 2014:2025
cl <- function(model) vcovCL(model, cluster = ~ team)


# load the fourth-down data (first run is slow, after that it reads the saved file)

if (file.exists("pbp_all.rds")) {
  pbp_all <- readRDS("pbp_all.rds")
} else {
  pbp_all <- load_4th_pbp(seasons) |> filter(season_type == "REG")
  saveRDS(pbp_all, "pbp_all.rds")
}

sched <- load_schedules(seasons) |> filter(game_type == "REG")


# clean up the plays and make the variables we use

d4 <- pbp_all |>
  filter(!is.na(go_boost),
         play_type %in% c("run", "pass", "punt", "field_goal")) |>
  mutate(
    actual = case_when(play_type %in% c("run", "pass") ~ "go",
                       play_type == "punt" ~ "punt",
                       TRUE ~ "fg"),
    went = actual == "go",
    model_says_go = go_boost > 1,
    era = if_else(season >= 2018, "2018-2025", "2014-2017"),
    team = clean_team_abbrs(posteam),
    agree = went == (go_boost > 0),
    agree_tol = agree | abs(go_boost) <= 1,
    fake_kick = went & str_detect(coalesce(desc, ""),
                                  regex("punt formation|field goal formation",
                                        ignore_case = TRUE))
  )


# see how many plays the model scores and count the fake kicks

fourth_downs <- pbp_all |>
  filter(down == 4, play_type %in% c("run", "pass", "punt", "field_goal"))

fourth_downs |>
  group_by(season) |>
  summarise(plays = n(),
            usable = sum(!is.na(go_boost)),
            pct_usable = mean(!is.na(go_boost))) |>
  print()

fourth_downs |>
  mutate(period = if_else(qtr == 5, "Overtime", "Regulation")) |>
  group_by(period) |>
  summarise(plays = n(),
            usable = sum(!is.na(go_boost)),
            pct_usable = mean(!is.na(go_boost))) |>
  print()

c(plays = nrow(d4), games = n_distinct(d4$game_id))

d4 |> group_by(era) |> summarise(fake_kicks = sum(fake_kick)) |> print()


# exploratory summary and plots

d4 |>
  group_by(era) |>
  summarise(plays = n(),
            go_rate = mean(went),
            punt_rate = mean(actual == "punt"),
            fg_rate = mean(actual == "fg"),
            model_go_rate = mean(model_says_go),
            go_rate_when_model_says_go = mean(went[model_says_go]),
            mean_go_boost = mean(go_boost),
            conversion_rate = mean(fourth_down_converted[went], na.rm = TRUE)) |>
  print(width = Inf)

fig1 <- d4 |>
  group_by(season) |>
  summarise(Actual = mean(went), `Model recommends` = mean(model_says_go)) |>
  pivot_longer(-season) |>
  ggplot(aes(season, value, color = name)) +
  geom_line(linewidth = 1) +
  scale_y_continuous(labels = scales::percent) +
  labs(title = "Go-for-it rate vs. model recommendation, 2014-2025",
       x = "Season", y = "Share of fourth downs", color = NULL)
print(fig1)

fig2 <- d4 |>
  filter(model_says_go, ydstogo <= 10) |>
  group_by(era, ydstogo) |>
  summarise(go_rate = mean(went), .groups = "drop") |>
  ggplot(aes(ydstogo, go_rate, color = era)) +
  geom_line(linewidth = 1) +
  geom_point() +
  scale_x_continuous(breaks = 1:10) +
  scale_y_continuous(labels = scales::percent) +
  labs(title = "Go rate when the model says go, by yards to go",
       x = "Yards to go", y = "Share of coaches who went for it", color = "Era")
print(fig2)

fig3 <- d4 |>
  filter(model_says_go) |>
  mutate(zone = cut(yardline_100, c(0, 20, 40, 60, 80, 100))) |>
  group_by(era, zone) |>
  summarise(go_rate = mean(went), .groups = "drop") |>
  ggplot(aes(zone, go_rate, fill = era)) +
  geom_col(position = "dodge") +
  labs(title = "Go rate when the model says go, by field position",
       x = "Yards from opponent end zone", y = "Go rate", fill = "Era")
print(fig3)


# did teams follow the model more after 2018

agree_by_era <- d4 |>
  group_by(era) |>
  summarise(plays = n(),
            agree_n = sum(agree), agree_rate = mean(agree),
            agree_tol_n = sum(agree_tol), agree_rate_tol = mean(agree_tol))
print(agree_by_era)

prop.test(agree_by_era$agree_n, agree_by_era$plays, correct = FALSE)
prop.test(agree_by_era$agree_tol_n, agree_by_era$plays, correct = FALSE)

fig4 <- d4 |>
  group_by(season) |>
  summarise(Agreement = mean(agree)) |>
  ggplot(aes(season, Agreement)) +
  geom_line(linewidth = 1) +
  geom_point() +
  geom_vline(xintercept = 2018, linetype = "dashed") +
  scale_x_continuous(breaks = seasons) +
  scale_y_continuous(labels = scales::percent, limits = c(0, 1)) +
  labs(title = "Share of fourth downs where the decision matched the model",
       x = "Season", y = "Agreement rate")
print(fig4)

go_plays <- d4 |>
  filter(model_says_go) |>
  group_by(era) |>
  summarise(n = n(), attempts = sum(went), attempt_rate = mean(went))
print(go_plays)

prop.test(go_plays$attempts, go_plays$n, correct = FALSE)

fit <- glm(went ~ era * model_says_go + ydstogo + yardline_100 +
             score_differential + factor(qtr),
           data = d4, family = binomial)
ct <- coeftest(fit, vcov = cl(fit))
print(ct)

round(exp(cbind(OR = ct[, 1],
                lower = ct[, 1] - 1.96 * ct[, 2],
                upper = ct[, 1] + 1.96 * ct[, 2])), 3)


# does following the model go along with winning more

team_games <- bind_rows(
  sched |> transmute(season, team = home_team, pts = home_score,
                     opp_pts = away_score, team_spread = spread_line),
  sched |> transmute(season, team = away_team, pts = away_score,
                     opp_pts = home_score, team_spread = -spread_line)
) |>
  mutate(team = clean_team_abbrs(team),
         win_val = case_when(pts > opp_pts ~ 1, pts == opp_pts ~ 0.5, TRUE ~ 0))

team_season <- team_games |>
  group_by(season, team) |>
  summarise(win_pct = mean(win_val),
            point_diff_pg = mean(pts - opp_pts),
            avg_spread = mean(team_spread, na.rm = TRUE),
            .groups = "drop") |>
  inner_join(d4 |>
               group_by(season, team) |>
               summarise(agreement_pct = 100 * mean(agree),
                         agreement_tol_pct = 100 * mean(agree_tol),
                         .groups = "drop"),
             by = c("season", "team"))

count(team_season, season) |> print()

m_win <- lm(win_pct ~ agreement_pct + avg_spread, data = team_season)
coeftest(m_win, vcov. = cl(m_win))
coefci(m_win, vcov. = cl(m_win))

m_win_fe <- lm(win_pct ~ agreement_pct + avg_spread + factor(season),
               data = team_season)
coeftest(m_win_fe, vcov. = cl(m_win_fe))["agreement_pct", ]

m_win_tol <- lm(win_pct ~ agreement_tol_pct + avg_spread, data = team_season)
coeftest(m_win_tol, vcov. = cl(m_win_tol))
coefci(m_win_tol, vcov. = cl(m_win_tol))

m_pd <- lm(point_diff_pg ~ agreement_pct + avg_spread, data = team_season)
coeftest(m_pd, vcov. = cl(m_pd))

fig5 <- ggplot(team_season, aes(agreement_pct, win_pct)) +
  geom_point(alpha = 0.5) +
  scale_y_continuous(labels = scales::percent) +
  labs(title = "Team-season agreement with the model vs. winning percentage",
       x = "Agreement with model (%)", y = "Winning percentage")
print(fig5)


# check the model assumptions

fit_data <- model.frame(fit)

diag_df <- tibble(fitted = fitted(fit),
                  resid = residuals(fit, type = "response"),
                  went = fit_data$went,
                  ydstogo = fit_data$ydstogo,
                  yardline_100 = fit_data$yardline_100)

binned <- diag_df |>
  mutate(bin = ntile(fitted, 50)) |>
  group_by(bin) |>
  summarise(fitted = mean(fitted), resid = mean(resid), n = n()) |>
  mutate(se = 2 * sqrt(fitted * (1 - fitted) / n))

fig6 <- ggplot(binned, aes(fitted, resid)) +
  geom_point() +
  geom_line(aes(y = se), linetype = "dashed") +
  geom_line(aes(y = -se), linetype = "dashed") +
  geom_hline(yintercept = 0) +
  labs(title = "Binned residuals for the go-for-it logistic regression",
       x = "Predicted probability of going for it", y = "Average residual")
print(fig6)

diag_df |>
  mutate(decile = ntile(fitted, 10)) |>
  group_by(decile) |>
  summarise(predicted = mean(fitted), observed = mean(went)) |>
  print()

emp_logit <- function(df) {
  df |>
    group_by(x) |>
    summarise(n = n(), p = (sum(went) + 0.5) / (n() + 1)) |>
    filter(n >= 30) |>
    mutate(logit = log(p / (1 - p)))
}

fig7 <- diag_df |>
  filter(ydstogo <= 20) |>
  mutate(x = ydstogo) |>
  emp_logit() |>
  ggplot(aes(x, logit)) +
  geom_point() +
  geom_smooth(method = "lm", formula = y ~ x, se = FALSE) +
  labs(title = "Empirical log-odds of going for it vs. yards to go",
       x = "Yards to go", y = "Log-odds")
print(fig7)

fig8 <- diag_df |>
  mutate(x = 5 * round(yardline_100 / 5)) |>
  emp_logit() |>
  ggplot(aes(x, logit)) +
  geom_point() +
  geom_smooth(method = "lm", formula = y ~ x, se = FALSE) +
  labs(title = "Empirical log-odds of going for it vs. field position",
       x = "Yards from opponent end zone (5-yard bins)", y = "Log-odds")
print(fig8)

cor(fit_data[, c("ydstogo", "yardline_100", "score_differential")])
max(cooks.distance(fit))

par(mfrow = c(2, 2))
plot(m_win)
par(mfrow = c(1, 1))


# rerun the main results without fake kicks and with near-ties counted

run_checks <- function(data, label) {
  ag <- data |> group_by(era) |> summarise(n = n(), k = sum(agree))
  gp <- data |> filter(model_says_go) |> group_by(era) |>
    summarise(n = n(), k = sum(went))

  f <- glm(went ~ era * model_says_go + ydstogo + yardline_100 +
             score_differential + factor(qtr),
           data = data, family = binomial)
  ct_f <- coeftest(f, vcov = cl(f))["era2018-2025:model_says_goTRUE", ]

  ts <- data |>
    group_by(season, team) |>
    summarise(agreement_pct = 100 * mean(agree), .groups = "drop") |>
    inner_join(select(team_season, season, team, win_pct, avg_spread),
               by = c("season", "team"))
  m <- lm(win_pct ~ agreement_pct + avg_spread, data = ts)
  ct_m <- coeftest(m, vcov. = cl(m))["agreement_pct", ]

  tibble(sample = label,
         plays = nrow(data),
         agree_change = diff(ag$k / ag$n),
         agree_p = prop.test(ag$k, ag$n, correct = FALSE)$p.value,
         attempt_change = diff(gp$k / gp$n),
         attempt_p = prop.test(gp$k, gp$n, correct = FALSE)$p.value,
         interaction_OR = exp(ct_f[["Estimate"]]),
         interaction_p = ct_f[["Pr(>|z|)"]],
         win_coef = ct_m[["Estimate"]],
         win_p = ct_m[["Pr(>|t|)"]])
}

bind_rows(
  run_checks(d4, "Main sample"),
  run_checks(filter(d4, !fake_kick), "No fake kicks"),
  run_checks(mutate(d4, agree = agree_tol), "Near-ties count as agreement")
) |>
  mutate(across(ends_with("_p"), ~ format.pval(.x, eps = 0.001, digits = 2))) |>
  print(width = Inf)
