# surveyprep

<!-- badges: start -->
[![R-CMD-check](https://github.com/sarahakiki/surveyprep/actions/workflows/R-CMD-check.yaml/badge.svg)](https://github.com/sarahakiki/surveyprep/actions/workflows/R-CMD-check.yaml)
<!-- badges: end -->

Quality checks and raking weights for online survey data.

`surveyprep` covers the steps between fielding a survey and analyzing it:

1. **Flag low quality responses**, including speeders, straightliners and failed attention checks
2. **Pull population benchmarks** from the U.S. Census Bureau's American Community Survey API
3. **Rake weights** to those benchmarks, with trimming for extreme weights
4. **Check the cost of weighting** with the Kish design effect and effective sample size

## Installation

```r
# install.packages("remotes")
remotes::install_github("sarahakiki/surveyprep")
```

## Example

The package ships with `sim_survey`, 1,000 simulated panel respondents who skew older and more educated than the population, with 60 low effort respondents planted in.

### 1. Flag and drop low quality responses

```r
library(surveyprep)

flagged <- flag_quality(
  sim_survey,
  duration_col = "duration_sec",
  grid_cols = paste0("trust_", 1:5),
  attention_col = "attention",
  attention_pass = "Strongly disagree"
)
qc_summary(flagged)
#>              check n_flagged pct_flagged
#> 1          speeder        61         6.1
#> 2    straightliner        94         9.4
#> 3 failed_attention       105        10.5
#> 4             drop       157        15.7

clean <- flagged[!flagged$qc_drop, ]
```

Straightliners include some real respondents who simply agree with every item. That's why `drop_threshold` lets you require two or more failed checks before dropping someone.

### 2. Rake to population margins

```r
weighted <- rake_weights(clean, example_margins)
compare_margins(weighted, example_margins)
#>    variable        level unweighted_pct weighted_pct target_pct
#> 1 age_group        18-34           18.1         28.4         29
#> 2 age_group        35-54           34.6         33.3         33
#> 3 age_group          55+           47.2         38.4         38
#> 4    gender          Man           43.5         48.6         49
#> 5    gender        Woman           56.5         51.4         51
#> 6 education   HS or less           20.3         36.4         37
#> 7 education Some college           28.0         28.2         28
#> 8 education          BA+           51.7         35.4         35
```

Weights are trimmed to between 0.3 and 3 times the mean by default. Trimming is why the weighted figures land close to the targets rather than exactly on them. Set `trim = NULL` to hit the margins exactly, at the cost of more extreme weights.

### 3. Check what weighting cost you

```r
weight_diagnostics(weighted$weight)
#>     n effective_n design_effect min_weight max_weight    cv
#> 1 843       655.5         1.286      0.488          3 0.535
```

A design effect of 1.29 means the 843 weighted interviews carry about the precision of 656 unweighted ones.

## Real benchmarks from the Census API

`example_margins` holds round illustrative numbers. For real targets, pull ACS 5-year estimates and collapse them into your survey's categories:

```r
counts <- get_acs(c(male = "B01001_002E", female = "B01001_026E"), year = 2023)
gender_margin <- margins_from_counts(counts, list(Man = "male", Woman = "female"))
```

Pass `state = "06"` for California, or any two digit state FIPS code. Set a free [Census API key](https://api.census.gov/data/key_signup.html) in the `CENSUS_API_KEY` environment variable for heavier use.

## Design choices

- **Checks never drop rows on their own.** `flag_quality()` only adds columns, so the analyst decides what counts as low quality.
- **Raking fails loudly.** `rake_weights()` stops with a clear message if margins don't sum to 1, a level has no target, or a target level has no respondents, instead of silently producing bad weights.
- **API calls are separate from request building**, so `acs_request()` can be tested without a network connection.

## License

MIT
