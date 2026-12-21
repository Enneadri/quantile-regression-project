# Quantile Regression for Auto Insurance Claims

Our objective was to predict the 90th and 95th percentiles of an individual insurance claim’s cost given that a claim occurred.

Overall, we came very close to both targets. However, once we broke down our results by age, we noticed that the 80+ group in the U.S. and the 70+ group in France fell short of both.

## Running the code

Open `Related Research.Rproj` in RStudio and install any packages you’re missing.

```r
install.packages(c("insuranceData", "quantreg", "slam", "Rglpk"))
```

If you’re installing `Rglpk` from source, you’ll also need the GLPK development library.

Run one country at a time. The last two lines in each block show coverage and average loss by age.

```r
# U.S.
library(quantreg)  # We used rq() to check our results.
source("qr_autoclaim.R")
test_results(pred90, 0.90)
test_results(pred95, 0.95)

# France
source("qr_french_moters.R")
test_results_fr(pred90_fr, 0.90)
test_results_fr(pred95_fr, 0.95)

# Belgium
source("qr_belgium.R")
test_results_b(pred90_b, 0.90)
test_results_b(pred95_b, 0.95)
```

## Data

The scripts load AutoClaims from the insuranceData package and the French and Belgian data from [CASdatasets](https://github.com/dutangc/CASdatasets/tree/master/data).

| Country | Data used | Split by | Training claims | Test claims |
| --- | --- | --- | ---: | ---: |
| U.S. | AutoClaims, with `PAID` as the claim amount | Claim | 5,418 | 1,355 |
| France | freMTPL2sev and freMTPL2freq, matched by policy number (IDpol) | Policy | 21,115 | 5,329 |
| Belgium | beMTPL16, with age calculated as 2016 minus the insured’s birth year | Contract | 56,668 | 14,123 |

We used five-fold cross-validation to choose between the age model and the expanded model based on average quantile loss. For our baseline, we took the 90th or 95th percentile of the training claims and used that same cutoff for everyone.

## U.S. example

At the 95th percentile, coverage was 95.06% overall and 92.95% for drivers 80 and older. To check whether more training data helped this group, run this after the U.S. script.

```r
subset(variation, Model == "Age" & Target == 0.95 & Group == "80+")
```

We drew 20 samples at each size and used the same test claims each time. With 40% of the data for training, coverage averaged 93.077%. With 60%, it was 93.109%.

The summaries for France and Belgium are in `variation_fr` and `variation_b`.
