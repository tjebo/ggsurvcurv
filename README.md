# ggsurvcurv

Survival curves as ordinary ggplot2 layers:

- `geom_km()` draws Kaplan-Meier curves for right-censored data.
- `geom_icens()` draws Turnbull estimates for interval-censored data.
- `geom_surv()` covers both, with `method = "km"` or `method = "turnbull"`.

All of them can add a confidence band and ticks for censored observations. You keep
full control over scales, facets, themes and further layers.

## Installation


``` r
# install.packages("remotes")
remotes::install_github("tjebo/ggsurvcurv")
```

## Kaplan-Meier curves

Map `time` and `status` (0/1 or 1/2 for censored/event):


``` r
library(ggsurvcurv)
#> Loading required package: ggplot2
lung <- survival::lung

p <- ggplot(lung, aes(time = time, status = status, colour = factor(sex)))
p + geom_km()
#> Kaplan-Meier curves assume that:
#> * The time of each event is known. If events are only known to lie between two time points, such as two visits, use `geom_icens()`.
#> * The data have one row per individual. Map `id` to check this, for example `aes(id = patient)`.
#> This message is shown once per session. To turn it off, use `options(ggsurvcurv.quiet = TRUE)`.
```

![plot of chunk km](man/figures/README-km-1.png)

Switch on the band and the ticks:


``` r
p + geom_km(band = TRUE, ticks = TRUE)
```

![plot of chunk km-band](man/figures/README-km-band-1.png)

## Interval-censored data

Map the last time before the event to `time` and the first time after it to
`time2`. Use `NA` in `time2` for right-censored and in `time` for left-censored
observations.


``` r
set.seed(1)
event <- rexp(100, rate = 0.1)
visits <- data.frame(
  last_without = pmin(floor(event / 3) * 3, 18),
  first_with = ifelse(event < 18, ceiling(event / 3) * 3, NA)
)

ggplot(visits, aes(time = last_without, time2 = first_with)) +
  geom_icens(band = TRUE, ticks = TRUE)
```

![plot of chunk icens](man/figures/README-icens-1.png)

## Which one should I use?

It depends on how you know the event times:

- **`geom_km()`** if you know when each event happened, such as a date of death.
- **`geom_icens()`** if at least some events are only known to lie between two
  time points, such as disease progression noticed at a clinic visit.

**Kaplan-Meier needs exact event times.** It only allows for one kind of
uncertainty: people who had no event until they were last seen
(right-censoring). It does not account for an event that happened at an unknown
time between two visits. Using the visit date as the event time places events
later than they really happened, so survival looks better than it was.
`geom_km()` reminds you of this once per session.

Turnbull's estimator generalises Kaplan-Meier. `geom_icens()` can therefore also
draw ordinary right-censored data: set `time2` equal to `time` for events, and to
`NA` for censored observations. The curve is then the same as with `geom_km()`,
with these practical differences:

|              | `geom_km()`               | `geom_icens()`                             |
|--------------|---------------------------|--------------------------------------------|
| Aesthetics   | `time` and `status`       | `time` and `time2`                         |
| Calculation  | exact                     | iterative: tiny numerical differences, and slower on large data |
| Default band | Greenwood standard errors | robust standard errors                     |

For the same type of band, use
`geom_icens(band = TRUE, survfit.args = list(robust = FALSE))`.

`geom_surv()` lets you choose the estimator with an argument. These two are
equivalent:


``` r
p + geom_km(band = TRUE)
p + geom_surv(method = "km", band = TRUE)
```

## One row per individual

Survival curves need **one row per individual**, not one row per visit. In long
format, every row counts as another person and the curve is wrong. This is easy to
miss, because `survival::Surv()` and `survfit()` do not complain:


``` r
long <- data.frame(
  patient = c("a", "a", "a", "b", "b", "c", "c", "c"),
  month = c(1, 2, 3, 1, 2, 1, 2, 3),
  event = c(0, 0, 1, 0, 1, 0, 0, 0)
)
one_row <- data.frame(
  patient = c("a", "b", "c"), month = c(3, 2, 3), event = c(1, 1, 0)
)

library(survival)
summary(survfit(Surv(month, event) ~ 1, data = long))$surv # wrong
#> [1] 0.8 0.4
summary(survfit(Surv(month, event) ~ 1, data = one_row))$surv
#> [1] 0.6666667 0.3333333
```

Map `id` to have this checked:


``` r
ggplot(long, aes(time = month, status = event, id = patient)) +
  geom_km()
#> Error in `geom_km()`:
#> ! Problem while computing stat.
#> ℹ Error occurred in the 1st layer.
#> Caused by error:
#> ! Survival curves need one row per individual, but 3 `id` value(s) occur more than once in the same curve: a, b, c.
#> Data in long format (one row per visit) must be summarised first, see `?geom_surv`.
```

For events noticed at visits, summarise long data to the last visit without and
the first visit with the event, and use `geom_icens()`:


``` r
library(dplyr)

long |>
  group_by(patient) |>
  summarise(
    last_without = max(-Inf, month[event == 0]),
    first_with = min(Inf, month[event == 1])
  )
#> # A tibble: 3 × 3
#>   patient last_without first_with
#>   <chr>          <dbl>      <dbl>
#> 1 a                  2          3
#> 2 b                  1          2
#> 3 c                  3        Inf
```

## Transformations

`trans` can be `"event"`, `"cumhaz"`, `"cloglog"` or your own function:


``` r
p + geom_km(trans = "event", band = TRUE) + labs(y = "Cumulative events")
```

![plot of chunk trans](man/figures/README-trans-1.png)

## Acknowledgements

ggsurvcurv started in 2020 as a fork of [ggkm](https://github.com/sachsmc/ggkm) by
Michael C Sachs, who wrote the original Kaplan-Meier geoms and stats and is
credited as an author. It is now developed independently, so please report
problems [here](https://github.com/tjebo/ggsurvcurv/issues), not to ggkm.

The package builds on [ggplot2](https://ggplot2.tidyverse.org/) and
[survival](https://CRAN.R-project.org/package=survival).

## License

MIT, see [LICENSE.md](LICENSE.md). Copyright of the original ggkm code: Michael C Sachs.
