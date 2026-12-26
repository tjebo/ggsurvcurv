# ggsurvcurv

Survival curves as ordinary ggplot2 layers. There are two geoms:

- `geom_km()` draws Kaplan-Meier curves for right-censored data.
- `geom_icens()` draws Turnbull estimates for interval-censored data.

Both can add a confidence band and ticks for censored observations. You keep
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
