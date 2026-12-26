# ggsurvcurv

Survival curves as ordinary ggplot2 layers:

- `geom_km()` draws Kaplan-Meier curves for right-censored data.
- `geom_icens()` draws Turnbull estimates for interval-censored data.
- `geom_surv()` covers both, with `method = "km"` or `method = "turnbull"`.
- `geom_risktable()` writes the number at risk.

The curves can have a confidence band and ticks for censored observations. You keep
full control over scales, facets, themes and further layers.

## Installation


``` r
# install.packages("remotes")
remotes::install_github("tjebo/ggsurvcurv")
```

## Kaplan-Meier curves

Map `time` and `status` (0/1, 1/2 or `FALSE`/`TRUE` for censored/event):


``` r
library(ggsurvcurv)
#> Loading required package: ggplot2
lung <- survival::lung
lung$sex <- factor(lung$sex, labels = c("Male", "Female"))

p <- ggplot(lung, aes(time = time, status = status, colour = sex))
p + geom_km()
#> Did you include only one row per individual? See ?geom_surv
#> Kaplan-Meier needs exact event times. For events between two time points, use method = "turnbull" or geom_icens()
```

![plot of chunk km](man/figures/README-km-1.png)

Switch on the band and the ticks:


``` r
p + geom_km(band = TRUE, ticks = TRUE)
```

![plot of chunk km-band](man/figures/README-km-band-1.png)

## Number at risk

`geom_risktable()` makes a second plot with the number at risk at each break of the x
axis. Combine it with the curve using [patchwork](https://patchwork.data-imaginist.com/):


``` r
library(patchwork)

curve <- p + geom_km(band = TRUE, ticks = TRUE)
table <- p + geom_risktable(aes(y = sex)) + scale_y_discrete(limits = rev)

curve / table + plot_layout(heights = c(5, 1)) &
  scale_x_continuous(breaks = seq(0, 1000, 200))
```

![plot of chunk risktable](man/figures/README-risktable-1.png)

`&` gives both plots the same axis, and the numbers follow its breaks. The table look
comes from `theme_risktable()`, which is used by default. Change it by adding a
`theme()`, or turn it off with `geom_risktable(theme = NULL)`.

It also works for interval-censored data (see below). The numbers are then estimates,
because it is not always known who already had the event, and the title says so.

## Interval-censored data

Map the last time before the event to `time` and the first time after it to
`time2`. Use `NA` in `time2` for right-censored and in `time` for left-censored
observations.

The `pbcseq` data in the survival package come from patients with a liver disease
who were examined at repeated visits. How long did it take until an enlarged liver
was first noticed, in patients without it at the start?


``` r
library(dplyr)

# One row per patient: the first visit with an enlarged liver, and the last visit
# without it before that. Deaths count as censored.
liver <- survival::pbcseq |>
  filter(!is.na(hepato)) |>
  group_by(id, trt) |>
  filter(hepato[day == 0] == 0) |>
  summarise(
    first_with = min(Inf, day[hepato == 1]) / 365.25,
    last_without = max(day[hepato == 0 & day / 365.25 < first_with]) / 365.25,
    .groups = "drop"
  ) |>
  mutate(treatment = ifelse(trt == 1, "D-penicillamine", "Placebo"))

q <- ggplot(liver, aes(time = last_without, time2 = first_with, colour = treatment))
curve <- q + geom_icens(band = TRUE, ticks = TRUE) +
  labs(x = "Years", y = "Without enlarged liver")
table <- q + geom_risktable(aes(y = treatment)) + scale_y_discrete(limits = rev)

curve / table + plot_layout(heights = c(5, 1))
```

![plot of chunk icens](man/figures/README-icens-1.png)

## Which one should I use?

It depends on how you know the event times:

- **`geom_km()`** for right-censored data: you know when each event happened, such
  as a date of death.
- **`geom_icens()`** for interval-censored data: at least some events are only
  known to lie between two time points, such as disease progression noticed at a
  clinic visit.

**Kaplan-Meier needs exact event times.** It only allows for one kind of
uncertainty: people who had no event until they were last seen
(right-censoring). It does not account for an event that happened at an unknown
time between two visits. Using the visit date as the event time places events
later than they really happened, so survival looks better than it was.
`geom_km()` reminds you of this once per session.

Turnbull's estimator generalises Kaplan-Meier. `geom_icens()` can therefore also
draw ordinary right-censored data: set `time2` equal to `time` for events, and to
`NA` for censored observations. The result is then the same as with `geom_km()`. With real
intervals, there are some practical differences:

|              | `geom_km()`               | `geom_icens()`                             |
|--------------|---------------------------|--------------------------------------------|
| Aesthetics   | `time` and `status`       | `time` and `time2`                         |
| Calculation  | direct                    | iterative, slower on large data            |
| Default band | Greenwood standard errors | robust standard errors                     |

`geom_surv()` lets you choose the estimator with an argument.


``` r
# Right-censored data. method = "km" is the default
p + geom_km(band = TRUE)
# is equivalent to:
p + geom_surv(band = TRUE)

# Interval-censored data
q + geom_icens(band = TRUE)
# is equivalent to:
q + geom_surv(method = "turnbull", band = TRUE)
```

## Coding of `status`

`status` can be 0/1, 1/2 or `FALSE`/`TRUE` for censored/event. If your
data have other values, add a column that states what counts as an event:


``` r
# survival::pbc has 0 = censored, 1 = transplant, 2 = dead
survival::pbc |>
  mutate(event = status == 2) |>
  ggplot(aes(time = time, status = event)) +
  geom_km()

# The same, without preparing the data
ggplot(survival::pbc, aes(time = time, status = status == 2)) +
  geom_km()
```

Any other coding is an error. `survival::Surv()` is less strict: with the values 0, 1
and 2, it only gives a warning, takes 1 as censored and turns 0 into missing values.

## One row per individual

Survival curves need **one row per individual**, not one row per visit. In long
format, every row counts as another person and the curve is wrong. This is easy to
miss, because `survival::Surv()` and `survfit()` do not complain. ggsurvcurv
reminds you once per session.

If follow-up ends with the event, keep the last row of each individual:


``` r
long <- data.frame(
  patient = c("a", "a", "a", "b", "b", "c", "c", "c"),
  month = c(1, 2, 3, 1, 2, 1, 2, 3),
  event = c(0, 0, 1, 0, 1, 0, 0, 0)
)

long |>
  group_by(patient) |>
  slice_max(month, n = 1, with_ties = FALSE)
#> # A tibble: 3 × 3
#> # Groups:   patient [3]
#>   patient month event
#>   <chr>   <dbl> <dbl>
#> 1 a           3     1
#> 2 b           2     1
#> 3 c           3     0
```

### Rows after the event

**If individuals are still followed after their event, do not simply keep the last
row.** The event is then placed too late, or lost if the later rows no longer show
it, and nothing warns you. Here, patients a and b both have the event in month 2:


``` r
followed <- data.frame(
  patient = c("a", "a", "a", "a", "b", "b", "b", "c", "c", "c"),
  month = c(1, 2, 3, 4, 1, 2, 3, 1, 2, 3),
  event = c(0, 1, 1, 1, 0, 1, 0, 0, 0, 0)
)

# Wrong: too late for a, lost for b
followed |>
  group_by(patient) |>
  slice_max(month, n = 1, with_ties = FALSE)
#> # A tibble: 3 × 3
#> # Groups:   patient [3]
#>   patient month event
#>   <chr>   <dbl> <dbl>
#> 1 a           4     1
#> 2 b           3     0
#> 3 c           3     0

# Right: the first row with the event, otherwise the last row
followed |>
  group_by(patient) |>
  summarise(
    time = if (any(event == 1)) min(month[event == 1]) else max(month),
    status = max(event)
  )
#> # A tibble: 3 × 3
#>   patient  time status
#>   <chr>   <dbl>  <dbl>
#> 1 a           2      1
#> 2 b           2      1
#> 3 c           3      0
```

### Interval-censored data

If events are noticed at visits, use the first visit with the event and the last
visit without it before that:


``` r
followed |>
  group_by(patient) |>
  summarise(
    first_with = min(Inf, month[event == 1]),
    last_without = max(-Inf, month[event == 0 & month < first_with])
  )
#> # A tibble: 3 × 3
#>   patient first_with last_without
#>   <chr>        <dbl>        <dbl>
#> 1 a                2            1
#> 2 b                2            1
#> 3 c              Inf            3
```

## Transformations

By default, the curve shows the survival probability S(t). `trans` shows the same
estimate in another way:

| `trans`     | Shows                 | Formula         | Use it to                                    |
|-------------|-----------------------|-----------------|----------------------------------------------|
| `"event"`   | Cumulative events     | 1 - S(t)        | show who had the event, in particular if events are rare |
| `"cumhaz"`  | Cumulative hazard     | -log(S(t))      | see how the event rate changes over time     |
| `"cloglog"` | Complementary log-log | log(-log(S(t))) | check the proportional hazards assumption    |

**`"event"`** starts at 0 and rises. With competing events, such as death from another
cause, it overestimates the proportion with the event.


``` r
p + geom_km(trans = "event", band = TRUE) + labs(y = "Cumulative events")
```

![plot of chunk trans-event](man/figures/README-trans-event-1.png)

**`"cumhaz"`**: the slope is the event rate (hazard). A straight line means a constant
rate. Here, the lines get steeper, so the rate rises over time. The values are not
probabilities and can be greater than 1.


``` r
p + geom_km(trans = "cumhaz", band = TRUE) + labs(y = "Cumulative hazard")
```

![plot of chunk trans-cumhaz](man/figures/README-trans-cumhaz-1.png)

**`"cloglog"`** is used with a logarithmic time axis. If the hazards are proportional, as
assumed by the Cox model, the curves have about the same vertical distance everywhere.
The early part is based on few events and is often erratic. Here, the curves move somewhat
closer together over time, so the assumption deserves a closer look, for example with
`survival::cox.zph()`.


``` r
p + geom_km(trans = "cloglog") + scale_x_log10() + labs(y = "log(-log(survival))")
```

![plot of chunk trans-cloglog](man/figures/README-trans-cloglog-1.png)

You can also use your own function, for example `trans = function(s) 100 * s` for percent.

## Similar packages

Many packages draw survival curves with ggplot2. ggsurvcurv is for you if you want to
build the plot yourself: the curve is an ordinary layer that is estimated from the data
and aesthetics, like `geom_smooth()`. It works with facets, scales and other layers
without fitting a model first.

| Package | Approach | Consider it for |
|---|---|---|
| [ggsurvfit](https://CRAN.R-project.org/package=ggsurvfit) | Plots a fitted `survfit` object and adds elements with `+` | Publication-ready figures with risk tables |
| [survminer](https://CRAN.R-project.org/package=survminer) | One function, `ggsurvplot()`, for a fitted `survfit` object | Complete figures with risk tables and p-values |
| [GGally](https://CRAN.R-project.org/package=GGally) | One function, `ggsurv()`, for a fitted `survfit` object | A quick plot |
| [ggquickeda](https://CRAN.R-project.org/package=ggquickeda) | Shiny app, also has `geom_km()`, `geom_kmband()` and `geom_kmticks()` | Exploring data interactively |
| [ggplot2.utils](https://CRAN.R-project.org/package=ggplot2.utils) | Has `geom_km()` and `geom_km_ticks()` | Kaplan-Meier layers without a confidence band |
| [surviveR](https://CRAN.R-project.org/package=surviveR) | Adds ready-made layers for several models | Cox and parametric models |
| [pammtools](https://CRAN.R-project.org/package=pammtools) | `geom_surv()` and `geom_hazard()` draw estimates that you supply | Piecewise exponential additive models |

Packages that plot a `survfit` object can also show
interval-censored data if you fit the model yourself. `geom_icens()` does this directly
from the data.

Some of these packages have functions of the same name. If you load several of them, use
for example `ggsurvcurv::geom_km()`.

## Acknowledgements

ggsurvcurv started in 2020 as a fork of [ggkm](https://github.com/sachsmc/ggkm) by
Michael C Sachs, who wrote the original Kaplan-Meier geoms and stats and is
credited as an author. It is now developed independently, so please report
problems [here](https://github.com/tjebo/ggsurvcurv/issues), not to ggkm.

The package builds on [ggplot2](https://ggplot2.tidyverse.org/) and
[survival](https://CRAN.R-project.org/package=survival).

## License

MIT, see [LICENSE.md](https://github.com/tjebo/ggsurvcurv/blob/master/LICENSE.md).
