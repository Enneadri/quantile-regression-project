# Quantile Regression for Auto Insurance Claims

Can a model reach 95% coverage overall and still set the cutoff too low for one age group?

We used quantile regression to estimate the 90th and 95th percentiles of individual claim costs in the U.S., France and Belgium. In the U.S., 95.06% of the test claims fell at or below the cutoff we predicted for the 95th percentile. Once we broke down our results by age, we noticed that coverage was only 92.95% for drivers 80 and older. Out of the 156 claims in this group, 11 exceeded their predicted cutoff.

We wanted to see if more training data would help. We used 40% of each dataset for training, then 60%. We repeated this 20 times at each size and used the same test claims each time. Our results became more consistent, but average coverage for the U.S. 80+ group at the 95th percentile was about 93.1% either way.

## How we prepared the data

| Dataset | What we did | Training claims | Test claims |
| --- | --- | ---: | ---: |
| U.S. | We split `AutoClaims` from the `insuranceData` package by claim and used `PAID` as the claim amount. | 5,418 | 1,355 |
| France | We matched each claim in `freMTPL2sev` to its policy in `freMTPL2freq` using `IDpol`. We kept claims from the same policy together. | 21,115 | 5,329 |
| Belgium | We used `beMTPL16` and calculated age by subtracting the insured’s birth year from 2016. We kept claims from the same contract together. | 56,668 | 14,123 |

For each percentile, we compared the age-only model with the expanded model using five-fold cross-validation. We chose the one with the lower average quantile loss and fit it again on the full training set. For our baseline, we took the 90th or 95th percentile of the training claims and used that same cutoff for everyone.

## How to run the code

Download and unzip the repository, then open `Related Research.Rproj` in RStudio. Install these packages once.

```r
install.packages(c("insuranceData", "quantreg", "slam", "Rglpk"))
```

If you’re installing `Rglpk` from source, you’ll also need the GLPK development library.

Run one country at a time. The French and Belgian scripts download their data directly from [CASdatasets](https://github.com/dutangc/CASdatasets/tree/master/data), so you’ll need an internet connection.

```r
# U.S.
library(quantreg)  # We used rq() to check our results.
source("qr_autoclaim.R", print.eval = TRUE)

# France
source("qr_french_moters.R", print.eval = TRUE)

# Belgium
source("qr_belgium.R", print.eval = TRUE)
```

The results print in the R console. To check the U.S. example above, run these two lines after `qr_autoclaim.R` finishes.

```r
test_results(pred95, 0.95)
subset(variation, Model == "Age" & Target == 0.95 & Group == "80+")
```

The first line shows coverage overall and by age. The second shows the mean and standard deviation of coverage for the 80+ group at each training size. For France and Belgium, the training sample summaries are in `variation_fr` and `variation_b`.
