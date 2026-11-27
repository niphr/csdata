# Population (Norway)

[`csdata::nor_population_by_age_cats()`](https://niphr.github.io/csdata/reference/nor_population_by_age_cats.md)
returns population counts for Norway. The dataset covers population as
of 1 January each year, by location and age category.

## National trend

``` r
pd <- csdata::nor_population_by_age_cats()[granularity_geo %in% "nation" & calyear>=1990]

q <- ggplot(pd, aes(x=calyear, y = pop_jan1_n))
q <- q + geom_line()
q <- q + geom_point(mapping = aes(color = imputed))
q <- q + scale_x_continuous("Calendar year (calyear)")
q <- q + scale_y_continuous("Population as of Jan 1 (pop_jan1_n)")
q <- q + scale_color_discrete("Imputed")
q <- q + labs(title = "Norway (nation_nor)")
q
```

![](population_norway_files/figure-html/unnamed-chunk-2-1.png)

## Reference tables

The tables below show `pop_jan1_n` (population as of 1 January) for each
location and calendar year.

[TABLE]

[TABLE]

[TABLE]
