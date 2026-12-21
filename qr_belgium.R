
#quantile loss function
quantile_loss <- function(y, y_hat, tau) {
  residual <- y -y_hat
  loss <- ifelse(
    residual >= 0, tau*residual,
    (tau -1)*residual)
  return(loss)}

#Linear programming, THis function returns weights of loss
fit_lp <- function(X, y, theta) {
  T_obs <- nrow(X)
  K <- ncol(X)
  iota <- rep(1, T_obs)
  cost <- c(rep(0, K),theta *iota,(1 -theta) * iota)
  return(cost)}

#This function returns coefficients that minimize quantile loss
fit_model <- function(X, y, theta) {
  T_obs <- nrow(X)
  K <- ncol(X)
  I <- slam::simple_triplet_diag_matrix(rep(1, T_obs))  #constraint matrix
  A <- cbind(slam::as.simple_triplet_matrix(X), I, -I)
  
  bounds <- list(lower = list(ind = 1:K, val = rep(-Inf, K)))
  
  #Solve
  sol <- Rglpk::Rglpk_solve_LP(obj = fit_lp(X, y, theta),mat = A,dir = rep("==", T_obs),rhs = y,bounds = bounds)
  stopifnot(sol$status ==0)
  
  b_hat <-sol$solution[1:K]
  names(b_hat) <-colnames(X)
  
  return(b_hat)}


cv_loss <- function(theta) {
  baseline <-numeric(length(y))
  age <-numeric(length(y))
  expanded <-numeric(length(y))
  
  for (k in 1:5) {
    training <- fold != k
    validation <- fold == k
    #Baseline
    baseline[validation] <- quantile(
      y[training], theta, type = 1)
    
    b_age <- fit_model(X_age[training, ], y[training], theta)
    b_expanded <- fit_model(X[training, ], y[training], theta)
    
    age[validation] <- X_age[validation, ] %*% b_age
    expanded[validation] <- X[validation, ] %*% b_expanded
  }
  return(c(Baseline = mean(quantile_loss(y, baseline, theta)),Age = mean(quantile_loss(y, age, theta)),Expanded = mean(quantile_loss(y, expanded, theta))))
}


repo <- "https://raw.githubusercontent.com/dutangc/CASdatasets/master/data/"

file <- tempfile()
download.file(paste0(repo, "beMTPL16.rda"), file, mode = "wb")
load(file)

b<-beMTPL16

colSums(is.na(b))

b$AGE <- 2016 - b$insured_birth_year

set.seed(317)
ids <-unique(b$insurance_contract)
train_ids<- sample(ids, floor(0.8 * length(ids)))
in_train <- b$insurance_contract %in%train_ids
b_train<- b[in_train, ]
b_test<- b[!in_train, ]

stopifnot(!any(b_train$insurance_contract %in%b_test$insurance_contract))
nrow(b_train)
nrow(b_test)

#amount
y <- b_train$claim_value
#age
X_age <- model.matrix(~ AGE, data=b_train)
#expand
X <- model.matrix(~AGE+vehicle_age+vehicle_power+driver_license_age+policy_holder_age +mileage,data =b_train)
dim(X_age)
dim(X)

#five folds
contract_fold <-sample(rep(1:5,length.out=length(train_ids)))
fold <- contract_fold[match(b_train$insurance_contract,train_ids)]
table(contract_fold)
table(fold)

#compare
cv_results_b <-rbind("90%" =cv_loss(0.90),"95%"=cv_loss(0.95))
cv_results_b

#refit
b90_b <- fit_model(X, y, 0.90)
b95_b <- fit_model(X, y, 0.95)
b90_b
b95_b

baseline90_b <- quantile(y, 0.90, type = 1)
baseline95_b <- quantile(y, 0.95, type = 1)
baseline90_b #90th percentile under baseline
baseline95_b #95th percentile under baseline

age_group_b <- cut(b_test$AGE, breaks = c(64, 70, 80, Inf), labels = c("64-69", "70-79", "80+"),
                   right = FALSE)
table(age_group_b)

X_test_b <- model.matrix(~ AGE +vehicle_age +vehicle_power +
    driver_license_age +policy_holder_age +mileage,
  data = b_test)

pred90_b <-drop(X_test_b %*% b90_b) #predicted
pred95_b <-drop(X_test_b %*% b95_b)

y_test_b <- b_test$claim_value #actual

test_results_b <- function(predicted, theta) {
  covered <- y_test_b <= predicted
  loss <- quantile_loss(y_test_b, predicted, theta)
  
  data.frame(
    Group = c("Overall", levels(age_group_b)),
    Claims = c(length(covered), table(age_group_b)),
    Exceedances = c(sum(!covered), tapply(!covered, age_group_b, sum)),
    Coverage = 100 * c(mean(covered), tapply(covered, age_group_b, mean)),
    Loss = c(mean(loss), tapply(loss, age_group_b, mean)))
}

#expanded
test_results_b(pred90_b, 0.90)
test_results_b(pred95_b, 0.95)

#baseline
test_results_b(baseline90_b, 0.90)
test_results_b(baseline95_b, 0.95)

#q crossibg
sum(pred95_b < pred90_b)
mean(pred95_b < pred90_b) * 100

#REDUCED SAMPLE STUDY
set.seed(1317)
draws_b <- data.frame()
sizes <- floor(c(0.40, 0.60) *length(ids))

for (n in sizes) {
  for (d in 1:20) {
    chosen <- sample(train_ids, n)
    rows <- b_train$insurance_contract %in% chosen
    for (theta in c(0.90, 0.95)) {
      coef_b <- fit_model(X[rows, ], y[rows], theta)#expanded
      pred <- drop(X_test_b %*% coef_b)
      base <- quantile(y[rows], theta, type = 1)#baseline
      
      expanded <- test_results_b(pred, theta)
      baseline <- test_results_b(base, theta)
      
      expanded$Model<-"Expanded"
      baseline$Model<-"Baseline"
      
      results <-rbind(expanded, baseline)
      
      results$TrainContracts <- n
      results$TrainClaims <-sum(rows)
      results$Draw <-d
      results$Target <-theta
      
      draws_b <- rbind(draws_b, results)
    }
    print(d)
  }
}
head(draws_b)
saveRDS(draws_b, "draws_b.rds") #save result
aggregate(TrainClaims ~ TrainContracts, draws_b, range)

mean_sd <- function(x) {
  avg <- mean(x)
  s <- sd(x)
  return(round(c(Mean = avg, SD = s), 3))
}

variation_b <- aggregate(cbind(Coverage, Loss) ~TrainContracts +Target +Model +Group,data = draws_b,
  FUN = mean_sd)

subset(variation_b,Group=="Overall")
expanded_b <- subset(variation_b,Model== "Expanded")

subset(expanded_b, Target==0.95)
subset(expanded_b, Target==0.90)

subset(variation_b, Model == "Expanded" & Group != "Overall")


##Check vehecle age
vehicle_group <- cut(b_test$vehicle_age, breaks = c(0, 5, 10, Inf),include.lowest=TRUE)
table(vehicle_group)
tapply(y_test_b<= pred95_b, vehicle_group,mean)*100

#check power and milege
check_group <- function(x) {group <-cut(x, unique(quantile(x)), include.lowest=TRUE)
  
  cbind(Claims = table(group),
    Coverage90 = tapply(y_test_b <= pred90_b, group, mean)*100,
    Coverage95 = tapply(y_test_b <= pred95_b,group, mean)*100)
}

check_group(b_test$vehicle_power)
check_group(b_test$mileage)
#liscence age
check_group(b_test$driver_license_age)
#this is time that person was insured with company
check_group(b_test$policy_holder_age)

