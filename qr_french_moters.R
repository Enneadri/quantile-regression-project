
#quantile loss function
quantile_loss <- function(y, y_hat, tau) {
  residual <- y -y_hat
  loss <- ifelse(
    residual >= 0, tau * residual,
    (tau -1) * residual)
  return(loss)}

#Linear programming, THis function returns weights of loss
fit_lp <- function(X, y, theta) {
  T_obs <- nrow(X)
  K <- ncol(X)
  iota <- rep(1, T_obs)
  cost <- c(
    rep(0, K),
    theta * iota,
    (1 - theta) * iota)
  return(cost)}

#This function returns coefficients that minimize quantile loss
fit_model <- function(X, y, theta) {
  T_obs <- nrow(X)
  K <- ncol(X)
  I <- slam::simple_triplet_diag_matrix(rep(1, T_obs))  # Constraint matrix
  A <- cbind(slam::as.simple_triplet_matrix(X), I, -I)
  
  bounds <- list(
    lower = list(ind = 1:K, val = rep(-Inf, K)))
  
  #Solve
  sol <- Rglpk::Rglpk_solve_LP(
    obj = fit_lp(X, y, theta),
    mat = A,
    dir = rep("==", T_obs),
    rhs = y,
    bounds = bounds)
  stopifnot(sol$status == 0)
  
  b_hat <- sol$solution[1:K]
  names(b_hat) <- colnames(X)

  return(b_hat)}


cv_loss <- function(theta) {
  baseline <- numeric(length(y))
  age <- numeric(length(y))
  expanded <- numeric(length(y))
  
  for (k in 1:5) {
    training <- fold != k
    validation <- fold == k
    
    #Baseline
    baseline[validation] <- quantile(
      y[training], theta, type = 1)
    
    b_age <- fit_model(X_age[training, ], y[training], theta) # Estimate coefficients for age model
    b_expanded <- fit_model(X[training, ], y[training], theta) # Coefficients for expanded model
    
    age[validation] <- X_age[validation, ] %*% b_age # Predict validation claims
    expanded[validation] <- X[validation, ] %*% b_expanded
  }
  return(c(
    Baseline = mean(quantile_loss(y, baseline, theta)),
    Age = mean(quantile_loss(y, age, theta)),
    Expanded = mean(quantile_loss(y, expanded, theta))
  ))
}

# FRENCH MOTOR INSURANCE
repo <- "https://raw.githubusercontent.com/dutangc/CASdatasets/master/data/"

load(url(paste0(repo, "freMTPL2freq.rda"), "rb"))
load(url(paste0(repo, "freMTPL2sev.rda"), "rb"))

freq <- freMTPL2freq
sev <- freMTPL2sev

names(freq)
names(sev)

#claim id
sev$claim_id <- seq_len(nrow(sev))
stopifnot(!anyDuplicated(freq$IDpol))

fr <- merge(sev, freq, by = "IDpol", all.x = TRUE)
fr <- fr[order(fr$claim_id), ]

head(fr)
dim(fr)

#check for duplicates and lost
stopifnot(
  identical(fr$claim_id, sev$claim_id),
  !anyNA(fr$ClaimNb))

#traning/test split by policy
set.seed(213)
ids <- unique(fr$IDpol)

train_ids <- sample(ids, floor(0.8 * length(ids)))
in_train <- fr$IDpol %in% train_ids

fr_train <- fr[in_train, ]
fr_test <- fr[!in_train, ]

#check for no overlapping policies
stopifnot(!any(fr_train$IDpol %in% fr_test$IDpol))
nrow(fr_train)
nrow(fr_test)

#claim amount
y <- fr_train$ClaimAmount

#Age model
X_age <- model.matrix(~ DrivAge, data = fr_train)

#expanded model
X <- model.matrix(
  ~ DrivAge + VehAge + VehPower +
    BonusMalus + VehGas + Region,
  data = fr_train)

#five folds by policy
policy_fold <- sample(
  rep(1:5, length.out = length(train_ids)))

fold <- policy_fold[match(fr_train$IDpol, train_ids)]

#fold size
table(policy_fold)
table(fold)

# Compare validation losses
cv_results_fr <- rbind(
  "90%" = cv_loss(0.90),
  "95%" = cv_loss(0.95))

cv_results_fr 

#refit
b90_fr <- fit_model(X, y, 0.90)
b95_fr <- fit_model(X, y, 0.95)

b90_fr
b95_fr

#baseline
baseline90_fr <- quantile(y, 0.90, type = 1)
baseline95_fr <- quantile(y, 0.95, type = 1)

baseline90_fr
baseline95_fr



#define age groups 
age_group_fr <- cut(
  fr_test$DrivAge,
  breaks = c(0, 25, 40, 55, 70, Inf),
  labels = c("Under 25", "25-39", "40-54","55-69", "70+"),
  right = FALSE)

table(age_group_fr)

X_test_fr <- model.matrix(~DrivAge+VehAge+VehPower+BonusMalus+VehGas+Region,data = fr_test)

stopifnot(identical(colnames(X_test_fr), colnames(X)))

pred90_fr <- drop(X_test_fr %*% b90_fr) #predicted
pred95_fr <- drop(X_test_fr %*% b95_fr)

y_test_fr <- fr_test$ClaimAmount #actual

#calculate
  test_results_fr <- function(predicted, theta) {
    covered <- y_test_fr <= predicted
    loss <- quantile_loss(y_test_fr, predicted, theta)
    data.frame( Group =c("Overall", levels(age_group_fr)),
      Claims = c(length(covered), table(age_group_fr)),
      Exceedances = c(sum(!covered), tapply(!covered, age_group_fr, sum)),
      Coverage = 100 * c(mean(covered),tapply(covered, age_group_fr, mean)),
      Loss = c(mean(loss),tapply(loss, age_group_fr, mean)))
  }

#expanded model
test_results_fr(pred90_fr,0.90)
test_results_fr(pred95_fr,0.95)
#baseline model
test_results_fr(baseline90_fr,0.90)
test_results_fr(baseline95_fr,0.95)
#quantile crossing
sum(pred95_fr <pred90_fr)
mean(pred95_fr <pred90_fr)*100


# reducing tranning data experiement
set.seed(1213)
draws_fr <- data.frame()
for (p in c(0.4, 0.6)) {
  n <- floor(p * length(ids))
  for (d in 1:20) {
    chosen <- sample(train_ids, n)
    rows <- fr_train$IDpol %in% chosen
    for (theta in c(0.90, 0.95)) {b <- fit_model(X[rows, ], y[rows], theta)
      pred <- drop(X_test_fr %*% b)
      base <- quantile(y[rows], theta, type = 1)
      
      results <- rbind(
        data.frame(test_results_fr(pred, theta), Model = "Expanded"),
        data.frame(test_results_fr(base, theta), Model = "Baseline"))
      
      results$TrainPolicies <-n
      results$TrainClaims <-sum(rows)
      results$Draw <-d
      results$Target <-theta
      
      draws_fr <- rbind(draws_fr, results)
    }
    print(d)
  }
}
head(draws_fr)

#counts
aggregate(TrainClaims ~ TrainPolicies, draws_fr, range)
mean_sd <- function(x) {
  avg <- mean(x)
  s <- sd(x)
  return(round(c(Mean = avg, SD = s), 3))}

variation_fr <- aggregate(cbind(Coverage, Loss)~TrainPolicies+Target+Model+Group,
  data = draws_fr,
  FUN = mean_sd)

#overall
subset(variation_fr, Group == "Overall")
#expanded
expanded_fr <- subset(variation_fr, Model == "Expanded")
#95th
subset(expanded_fr, Target == 0.95)
#90th
subset(expanded_fr, Target == 0.90)

