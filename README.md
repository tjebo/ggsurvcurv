Calculate and Display Kaplan Meier Curves using ggplot2
=======================================================

Installation
------------

This version of the package is not on CRAN. It can be installed with

    install.packages("ggplot2")
    devtools::install_github("tjebo/ggsurvcurv")

Basic usage
-----------

    library(ggsurvcurv)

    ## Loading required package: ggplot2

    ## Loading required package: survival

    ## Loading required package: scales

    ggplot(lung, aes(time = time, status = status)) + geom_km()

![](README_files/figure-markdown_strict/unnamed-chunk-1-1.png)

    ggplot(lung, aes(time = time, status = status)) + geom_km() + facet_wrap(~ sex)

![](README_files/figure-markdown_strict/unnamed-chunk-1-2.png)

    ggplot(lung, aes(time = time, status = status, color = factor(sex))) + geom_km()

![](README_files/figure-markdown_strict/unnamed-chunk-1-3.png)

Adding Tick marks
-----------------

Tick marks are displayed at censoring times that are also not event
times

    ggplot(lung, aes(time = time, status = status)) + geom_km() + geom_kmticks()

![](README_files/figure-markdown_strict/unnamed-chunk-2-1.png)

    ggplot(lung, aes(time = time, status = status)) + geom_km() + geom_kmticks(shape = 1)

![](README_files/figure-markdown_strict/unnamed-chunk-2-2.png)

Adding confidence bands
-----------------------

    ggplot(lung, aes(time = time, status = status, color = factor(sex))) + geom_km() + geom_kmband()

![](README_files/figure-markdown_strict/unnamed-chunk-3-1.png)

    ggplot(lung, aes(time = time, status = status, fill = factor(sex), color = factor(sex))) + geom_km() + geom_kmband()

![](README_files/figure-markdown_strict/unnamed-chunk-3-2.png)

    ggplot(lung, aes(time = time, status = status, color = factor(sex))) + geom_km() + geom_kmband(conf.int = .99)

![](README_files/figure-markdown_strict/unnamed-chunk-3-3.png)

    ggplot(lung, aes(time = time, status = status)) + geom_km() + geom_kmband(conf.int = .99) + facet_wrap(~ sex, labeller = "label_both")

![](README_files/figure-markdown_strict/unnamed-chunk-3-4.png)

Tranformations
--------------

    ggplot(lung, aes(time = time, status = status)) + geom_km(trans = "cumhaz") + 
      geom_kmticks(trans = "cumhaz") + geom_kmband(trans = "cumhaz") + ylab("Cumulative hazard")

![](README_files/figure-markdown_strict/unnamed-chunk-4-1.png)

    ggplot(lung, aes(time = time, status = status)) + geom_km(trans = "event") + 
      geom_kmticks(trans = "event") + geom_kmband(trans = "event") + ylab("Cumulative Events (CDF)")

![](README_files/figure-markdown_strict/unnamed-chunk-4-2.png)

    ## proportional hazards -> parallel lines on cloglog scale
    ggplot(lung, aes(time = time, status = status, color = factor(sex))) + geom_km(trans = "cloglog") + 
      geom_kmticks(trans = "cloglog") + geom_kmband(trans = "cloglog") + ylab("Complementary Log-Log") + scale_x_log10()

    ## Warning: Transformation introduced infinite values in continuous x-axis

    ## Warning: Transformation introduced infinite values in continuous x-axis

![](README_files/figure-markdown_strict/unnamed-chunk-4-3.png)

Acknowledgements
================

ggsurvcurv started in 2020 as a fork of [ggkm](https://github.com/sachsmc/ggkm) by
Michael C Sachs, who wrote the original Kaplan-Meier geoms and stats. It is now
developed independently, with the original author still credited as an author. Please report
problems with ggsurvcurv [here](https://github.com/tjebo/ggsurvcurv/issues), not to ggkm.

The package builds on [ggplot2](https://ggplot2.tidyverse.org/) and
[survival](https://CRAN.R-project.org/package=survival).

License
=======

MIT, see [LICENSE.md](LICENSE.md). Copyright of the original ggkm code: Michael C Sachs.
