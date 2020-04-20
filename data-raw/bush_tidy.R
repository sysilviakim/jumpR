library(dplyr)
library(purrr)
library(scales)
library(ggplot2)
library(gss)
library(jumpR)
data(bush_poll)

## This is a tidyverse take on the original replication code
## `Bush_Analysis_PA.R`

## Note that `any(date == dat2) == TRUE` and so on
## date2 == enddate, canpop2 == approve, poll2 == pollname.

bush_tidy <- bush_poll %>%
  filter(!is.na(approve)) %>%
  mutate(
    date.num = as.numeric(enddate),
    poll2 = pollname,
    pollname = as.factor(pollname)
  ) %>%
  group_by(pollname) %>%
  mutate(poll2 = ifelse(n() >= 3, poll2, "OTHER")) %>%
  rowwise() %>%
  mutate(
    ## Running averages
    run.ave = mean(
      .$approve[
        which(
          abs(
            as.numeric(as.Date(enddate)) -
              as.numeric(as.Date(.$enddate))
          ) < 8
        )
      ]
    )
  ) %>%
  ungroup() %>%
  left_join(
    ## Simplest Local Level Model
    ., {.} %>%
      group_by(enddate) %>%
      summarise(date_mean = mean(approve)) %>%
      bind_cols(
        ., tibble(arima2.fit = StructTS(.$date_mean)$fit[, 1])
      )
  )

## Smoothing Splines
ss1.orig <- ssanova(
  bush_tidy$approve ~ bush_tidy$date.num, method = "m", nbasis = 200
)
bush_tidy$ss1.orig.fit <- fitted(ss1.orig)

## Ratkovic Eng 2009 Algorithm
mixpen.canpop <- mix_pen(
  bush_tidy$date.num, bush_tidy$approve, k = 5, nbasis = 200
)
bush_tidy$mp <- mixpen.canpop$y

## Original Plot, with Running Averages Added
ggplot(data = bush_tidy, aes(x = as.POSIXct(enddate))) +
  geom_point(aes(y = approve), alpha = 0.1) +
  geom_line(aes(y = ss1.orig.fit, colour = "#e41a1c")) +
  geom_line(aes(y = mp, colour = "#377eb8")) +
  geom_line(aes(y = arima2.fit, colour = "black")) +
  geom_line(aes(y = run.ave, colour = "#ff7f00")) +
  scale_color_manual(
    labels = c(
      "Smoothing Splines", "Ratkovic Eng 2009",
      "Local Level Model", "Running Average"
    ),
    values = c("#e41a1c", "#377eb8", "black", "#ff7f00")
  ) +
  scale_x_datetime(breaks = "6 months", labels = date_format("%b\n%Y")) +
  xlab("Date") +
  ylab("Approval Rate of Bush (%)")

## Facet Style Plot
c("ss1.orig.fit", "mp", "arima2.fit", "run.ave") %>%
  set_names(., .) %>%
  map(
    ~ bush_tidy %>%
      select(enddate, approve, y := .x) %>%
      mutate(type = .x)
  ) %>%
  bind_rows() %>%
  mutate(
    type = factor(
      type, levels = c("mp", "ss1.orig.fit", "arima2.fit", "run.ave"),
      labels = c(
        "Ratkovic and Eng 2009", "Smoothing Splines",
        "Local Level Model", "Running Average"
      )
    )
  ) %>%
  ggplot(aes(x = as.POSIXct(enddate))) +
  facet_wrap( ~ type, ncol = 2) +
  geom_line(aes(y = y)) +
  geom_point(aes(y = approve), alpha = 0.05) +
  scale_x_datetime(breaks = "6 months", labels = date_format("%b\n'%y")) +
  xlab("Date") +
  ylab("Approval Rate of Bush (%)")

## Extra: Testing for Known Breaks
mixpen_known <- mix_pen(
  bush_tidy$date.num, bush_tidy$approve, k = 5, nbasis = 200,
  known = mixpen.canpop$breaks_selected
)

usethis::use_data(bush_tidy)
