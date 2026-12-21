# install.packages("insuranceData")
data("AutoClaims", package = "insuranceData")
claims <- AutoClaims

dim(claims)
names(claims)
head(claims)
str(claims)

#sp
set.seed(315)
n<- nrow(claims) #total number of claims
train_size <- floor(0.8*n)
train_rows <- sample(1:n, size = train_size) #randomly select 0.8n from data set 

train_set <- claims[train_rows, ]
test_set <- claims[-train_rows, ]

#quantile loss function
quantile_loss <- function(y, y_hat, tau) {
  residual <- y -y_hat
  loss <- ifelse(
    residual >= 0, tau * residual,
    (tau -1) * residual)
  return(loss)}

#Check
quantile_loss(1000, 900, 0.95)
quantile_loss(1000, 1100, 0.95)
quantile_loss(1000, 1000, 0.95)

#Age matrix
X_train <- cbind(
  Intercept = 1,
  AGE = train_set$AGE)

#Claims Amount vector
Y_train <- train_set$PAID

dim(X_train)
length(Y_train)
head(X_train)
head(Y_train)

#Intercept MODEL!
tau <- 0.95
average_loss <- function(intercept) {
  loss <- quantile_loss(Y_train, intercept, tau)
  return(mean(loss))}

intercept_result <- optimize(
  average_loss,
  interval = range(Y_train))

intercept_hat <- intercept_result$minimum
intercept_hat

#CHECK wuth built in function
sample_quantile <- quantile(Y_train, tau, type = 1) 
sample_quantile


# AGE MODEL
best_intercept <- function(slope) {
  adjusted_claims <- Y_train - slope*train_set$AGE
  intercept <- quantile(adjusted_claims, tau, type = 1)
  return(intercept)}

best_intercept(0)
best_intercept(10)
best_intercept(20)

#find which slope produce smnallest average quantile loss
age_loss <- function(slope) {
  intercept <- best_intercept(slope)
  predicted <- intercept + slope*train_set$AGE
  loss <- quantile_loss(Y_train, predicted, tau)
  return(mean(loss))
}

age_loss(0)
age_loss(10)
age_loss(20)

#determine slope
optimal_slope <- optimize(
  age_loss,
  interval = c(0, 20))

slope_hat <- optimal_slope$minimum
intercept_hat_age <- best_intercept(slope_hat)
min_avg_qloss <- optimal_slope$objective

intercept_hat_age
slope_hat
min_avg_qloss

#install.packages("quantreg")
#library(quantreg)

#Verify age model using rq function
rq_model <- rq(
  PAID ~ AGE,
  tau = tau,
  data = train_set)

coef(rq_model)

#My model
mymodel_loss <- age_loss(slope_hat)

#Reference model
rq_predictions <- fitted(rq_model)

rq_loss <- mean(
  quantile_loss(Y_train, rq_predictions, tau))

mymodel_loss #compare the two 
rq_loss

#EXPANDED MODEL:
#x is predictor martix
X <- model.matrix(~ AGE + GENDER + STATE + CLASS, data = train_set)

#Linear programming
theta <- 0.95
y <- Y_train
T_obs <- nrow(X)
K <- ncol(X)

#objective function
LP_objective <- function(b) {
  predicted <- X %*% b
  residual <- y - predicted
  r_plus <- pmax(residual, 0)
  r_minus <- pmax(-residual, 0)
  loss <- theta * sum(r_plus) + (1-theta) * sum(r_minus)
  return(loss)
}


b <- rep(0, K)
b[1] <- intercept_hat_age
b[2] <- slope_hat

b[1]
b[2]

#comparing
LP_objective(b) / T_obs 
mymodel_loss

#install.packages(c("Rglpk", "slam"))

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
  
  return(b_hat)
}

#Fit expanded models
b90 <- fit_model(X, y, 0.90)
b95 <- fit_model(X, y, 0.95)

#Verify rq()
check_loss <- function(b, theta) {
  predicted <- drop(X %*% b)
  reference <- quantreg::rq(
    PAID ~ AGE + GENDER + STATE + CLASS,
    data = train_set,
    tau = theta)
  
  my_loss <- mean( quantile_loss(y, predicted, theta))
  rq_loss <- mean(quantile_loss(y, fitted(reference), theta))
  
  return(c(my = my_loss, rq = rq_loss))}

# Compare 
rbind("90%" = check_loss(b90, 0.90),
  "95%" = check_loss(b95, 0.95))

#five fold cross validation
set.seed(315)
fold <- sample(rep(1:5, length.out = nrow(train_set)))
table(fold)

X_age <- model.matrix(~ AGE, data = train_set)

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


#compare
cv_results <- rbind(
  "90%" = cv_loss(0.90),
  "95%" = cv_loss(0.95))

cv_results

#table that includes earlier training loss
baseline90 <- quantile(y, 0.90, type = 1)
b_age90 <- fit_model(X_age, y, 0.90)

avg_loss <- function(predicted, theta) {
  mean(quantile_loss(y, predicted, theta))
}

#90th 
train90 <- c(
  Baseline = avg_loss(baseline90, 0.90),
  Age = avg_loss(X_age %*% b_age90, 0.90),
  Expanded = avg_loss(X %*% b90, 0.90))

#95th
train95 <- c(
  Baseline = avg_loss(sample_quantile, 0.95),
  Age = mymodel_loss,
  Expanded = avg_loss(X %*% b95, 0.95))

#Compare
loss_results <- rbind(
  "90% Training" = train90,
  "90% Validation" = cv_results["90%", ],
  "95% Training"= train95,
  "95% Validation" = cv_results["95%", ])

round(loss_results, 4)

#REFIT!!
b_age90 <- fit_model(X_age, y, 0.90)
b_age95 <- fit_model(X_age, y, 0.95)

b_age90 # age90th
b_age95 #age95th

baseline90 <- quantile(y, 0.90, type = 1)
baseline95 <- quantile(y, 0.95, type = 1)

baseline90
baseline95



#TESt SET
age_group <- cut(
  test_set$AGE,
  breaks = c(50, 60, 70, 80, Inf),
  labels = c("50-59", "60-69", "70-79", "80+"),
  right = FALSE)

X_test <- model.matrix(~ AGE, data = test_set)

pred90 <- drop(X_test %*% b_age90)
pred95 <- drop(X_test %*% b_age95)

y_test <- test_set$PAID #actual claim amount


test_results <- function(predicted, theta) {
  covered <- y_test <= predicted
  loss <- quantile_loss(y_test, predicted, theta)
  
  data.frame(
    Group = c("Overall", levels(age_group)),
    Claims = c(length(covered), table(age_group)),
    Exceedances = c(sum(!covered),
                    tapply(!covered, age_group, sum)),
    Coverage = 100 * c(mean(covered),
                       tapply(covered, age_group, mean)),
    Loss = c(mean(loss),
             tapply(loss, age_group, mean))
  )}

#age model
test_results(pred90, 0.90)
test_results(pred95, 0.95)
#baseline model
test_results(baseline90, 0.90)
test_results(baseline95, 0.95)

# of quantile crossing
sum(pred95 < pred90)
mean(pred95 < pred90) * 100

#Reduced training sample experiment
set.seed(233)
draws <- data.frame()
for (p in c(0.40, 0.60)) {
  n_train <- floor(p*nrow(claims))
  for (d in 1:20) {
    # Random
    rows <- sample.int(nrow(train_set), n_train)
    for (theta in c(0.90, 0.95)) {b <- fit_model(X_age[rows,], y[rows], theta)
      pred <- drop(X_test %*% b)
      base <- quantile(y[rows], theta, type = 1)e
      scores <- rbind(
        data.frame(Model = "Age",test_results(pred, theta)),
        data.frame(Model = "Baseline",test_results(base, theta)))
      
      draws <- rbind(draws, data.frame(
        TrainClaims = n_train,
        Draw = d,
        Target = theta,
        scores
      ))
    }
  }
}

head(draws)

variation <- aggregate(
  cbind(Coverage, Loss)~TrainClaims+Target+Model+Group,
  data = draws,
  FUN = function(x) round(c(Mean = mean(x), SD = sd(x)), 3))
#Overall
subset(variation, Group=="Overall")
#80+
subset(variation, Group=="80+")
#50-59
subset(variation, Group=="50-59")
#60-69
subset(variation, Group=="60-69")
#70-79
subset(variation, Group=="70-79")

#compare at 95th
subset(variation, Model=="Age"&Target == 0.95)

#compare at 90th
subset(variation, Model=="Age"&Target == 0.90)




