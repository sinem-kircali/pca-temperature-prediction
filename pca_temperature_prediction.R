### -- Directory set up -- ###
##############################
rm(list = ls())
# Dire§ctory setup
path <- getwd()
# setwd(path) — set your working directory here # Set working directory

### -- Loading packages and data -- ###
#######################################
#Loading packages
if (!require("pacman")) install.packages("pacman")
if (!requireNamespace("lubridate", quietly = TRUE)) install.packages("lubridate")
pacman::p_load(tidyverse, janitor, skimr,corrplot, broom, car, lmtest, sandwich, 
               knitr, glmnet, patchwork)
if (!require("pls")) install.packages("pls")
library(pls)


#loading the dataset (assumming the file is in the same folder as the r-markdown file)
df <- read.csv2("your_data.csv", sep=",", dec=".", header=TRUE, check.names=TRUE)

summary(df)
str(df)

### -- Pre cleaning and setting up of the data -- point 1##
#Fixing the date 
df <- df %>%
  mutate(Date = suppressWarnings(ymd(Date))) %>%   
  arrange(Date) %>%
  select(-Location.ID)

#Constructing the variable matrices
y_col <- "Max..temperature...C."
n <- nrow(df)

#we exclude the last observation for the independent variables, and don't include the first one for the dependent one
X_raw <- df[1:(n-1), , drop = FALSE]
y_vec <- df[[y_col]][2:n]

## -- Correlations -- point 2##
eda_df <- X_raw %>%
  mutate(NextDay_MaxTemp = y_vec) 

num_vars <- eda_df %>% select(where(is.numeric))
correlations <- cor(num_vars, use = "pairwise.complete.obs", method = "pearson")


cor_y <- sort(correlations[,"NextDay_MaxTemp"], decreasing = TRUE)
cor_table <- tibble(Variable = names(cor_y), Correlation = round(cor_y, 3))
print(cor_table)

corrplot::corrplot(correlations,type = "upper", tl.col = "black", tl.cex = 0.7,
                   order = "hclust", addCoef.col = "black", number.cex = 0.5)

#Scatterplots (one at a time if needed)
predictor_names <- setdiff(colnames(num_vars), "NextDay_MaxTemp")
for (colname in predictor_names) {
  p <- ggplot2::ggplot(eda_df, aes_string(x = colname, y = "NextDay_MaxTemp")) +
    ggplot2::geom_point(alpha = 0.35) +
    ggplot2::geom_smooth(method = "lm", se = FALSE) +
    ggplot2::labs(title = paste("Next-day Max Temp vs", colname),
                  x = colname, y = "Next-day Max Temperature (°C)") +
    ggplot2::theme_minimal(base_size = 10)
  print(p)                         # 🔧 must print inside loop
}

### Grid plots ###
predictor_names <- setdiff(colnames(num_vars), "NextDay_MaxTemp")

#list of ggplots
plot_list <- lapply(predictor_names, function(colname) {
  ggplot(eda_df, aes_string(x = colname, y = "NextDay_MaxTemp")) +
    geom_point(alpha = 0.4, color = "#2E86AB") +
    geom_smooth(method = "lm", se = FALSE, color = "darkred") +
    labs(title = paste("Next-day Max Temp vs", colname),
         x = colname, y = "Next-day Max Temperature (°C)") +
    theme_minimal(base_size = 10)
})

#6 plots per grid
plots_per_page <- 6
num_pages <- ceiling(length(plot_list) / plots_per_page)

for (i in seq_len(num_pages)) {
  start_idx <- (i - 1) * plots_per_page + 1
  end_idx <- min(i * plots_per_page, length(plot_list))
  grid_plots <- plot_list[start_idx:end_idx]
  print(wrap_plots(grid_plots, ncol = 3, nrow = 2))
}

### Train-test split ###

#Split (80% of observations for training)
n_total <- nrow(X_raw)
train_size <- floor(0.8 * n_total)

#Split X and y chronologically
X_train_df <- X_raw[1:train_size, , drop = FALSE]
X_test_df  <- X_raw[(train_size + 1):n_total, , drop = FALSE]

y_train <- y_vec[1:train_size]
y_test  <- y_vec[(train_size + 1):n_total]


### -- PCA -- ###
X_train_df <- dplyr::select(X_train_df, -Date)
X_test_df  <- dplyr::select(X_test_df, -Date)

res_pca <- princomp(X_train_df, cor = TRUE, scores = TRUE)


#summaries - question 5 & 6
summary(res_pca)                  #eigenvalues, Prop of Var, Cumulative
round(res_pca$loadings, 2)        #loadings (variables -> PCs)
screeplot(res_pca, main = "Scree Plot – PCA on Training Data", las = 1)

#Correlations between original vars and first four PCs 
print(round(cor(X_train_df, res_pca$scores[, 1:4]), 2))


####Graphic representation
# --- Cumulative Variance Table & Kaiser's Rule ---

#Extract standard deviations (eigenvalues = sd^2)
eigenvalues <- res_pca$sdev^2

#Calculate proportion and cumulative variance
prop_var <- eigenvalues / sum(eigenvalues)
cum_var <- cumsum(prop_var)

#Create a clean data frame
pca_var_table <- data.frame(
  PC = paste0("PC", 1:length(eigenvalues)),
  Eigenvalue = round(eigenvalues, 3),
  `Proportion of Variance` = round(prop_var, 3),
  `Cumulative Variance` = round(cum_var, 3)
)

# Display as table
print(pca_var_table)

# --- Kaiser's Rule ---
kaiser_components <- sum(eigenvalues > 1)
cat("\nAccording to Kaiser’s rule, keep", kaiser_components, "components (Eigenvalue > 1)\n")
# --- Kaiser's Rule Scree Plot ---
eigenvalues <- res_pca$sdev^2

pca_df <- data.frame(
  PC = 1:length(eigenvalues),
  Eigenvalue = eigenvalues
)

#Plot
plot(pca_df$PC, pca_df$Eigenvalue, type = "b", pch = 19, col = "red",
     xlab = "Principal Component", ylab = "Eigenvalue",
     main = "Kaiser’s Rule Scree Plot")
abline(h = 1, col = "blue", lty = 2, lwd = 2)
text(pca_df$PC, pca_df$Eigenvalue, 
     labels = round(pca_df$Eigenvalue, 2), 
     pos = 3, cex = 0.7, col = "darkred")

#components with Eigenvalue > 1
points(pca_df$PC[pca_df$Eigenvalue > 1],
       pca_df$Eigenvalue[pca_df$Eigenvalue > 1],
       col = "gold", pch = 19, cex = 1.5)

legend("topright", legend = c("Eigenvalues", "Kaiser cutoff (1)"),
       col = c("red", "blue"), pch = c(19, NA), lty = c(1, 2))

## - Permutation test -
permtestPCA <- function (X, nTests = 100, alpha = 0.05, center.data = TRUE, scale.data = TRUE, ...){
  # Perform a PCA permutation test
  n <- nrow(X)
  m <- ncol(X)
  X <- scale(X, center = center.data, scale = scale.data)
  if (scale.data) {a <- 1/(n - 1)} else {a <- 1}
  
  res.X      <- prcomp(X)
  eigs.X     <- res.X$sdev^2 
  eigs.Xperm <- matrix(0, m, nTests)
  Xperm      <- matrix(0, n, m)
  Xperm[, 1] <- X[, 1];
  for (i in 1:nTests){
    for (j in 2:m) {
      ind <- sort(runif(n), index.return = TRUE)$ix   # Find random permutation of values 1:n
      Xperm[, j] <- X[ind, j]
    }
    res.Xperm  <- prcomp(Xperm)
    eigs.Xperm[, i] <- res.Xperm$sdev^2 
  }
  
  perc.alpha <- matrix(0, m, 2)
  for (s in 1:m){
    perc.alpha[s,] <- quantile(eigs.Xperm[s,], c(alpha/2, 1 - alpha/2) )
  }
  plot(1:m, eigs.X, type = "b", col = "red", main = "Permutation test PCA", xlab = "Component", ylab = "Eigenvalue", ...)
  lines(1:m, perc.alpha[, 1], type = "b", col="blue")
  lines(1:m, perc.alpha[, 2], type = "b", col="blue")
  
  #String1 <- sprintf('%4.1f%% Confidence',Alpha/2)
  #String2 <- sprintf('%4.1f%% Confidence',100-Alpha/2)
  #legend('Data',String1,String2)
  string1 <- paste("Confidence: ",formatC(alpha/2, digits=3, width=5, format="f"))
  string2 <- paste("Confidence: ",formatC(1-alpha/2, digits=3, width=5, format="f"))
  
  legend("topright", inset=.05, c("Observed", string1, string2), 
         lty = c(1, 1, 1), col = c("red", "blue", "blue"), pch = c("o", "o", "o"))
  return(perc.alpha)
}

permtestPCA(X_train_df)

### Question 7 ###

#Biplot PC1 and PC2
rownames(res_pca$scores) <- rep(".", res_pca$n.obs)
biplot(res_pca, pc.biplot = TRUE, scale = 1, las = 1,
       col = c(rgb(0, 0, 0.5, 0.25), rgb(0.5, 0, 0)), cex = c(2, 0.6))

# => PC1 is the main climate gradient: warm & sunny (right) vs cold & wet (left), 
# PC2 shows wind and precipitation intensity: calm vs stormy days.

# Biplot for PC2 & PC3
biplot(res_pca, choices = c(2, 3), pc.biplot = TRUE, scale = 1, las = 1,
       col = c(rgb(0, 0, 0.5, 0.25), rgb(0.5, 0, 0)), cex = c(1, 0.6),
       xlab = "Comp.2", ylab = "Comp.3", main = "PCA Biplot: PC2 vs PC3")
# => PC3 separates windy conditions (high wind speed/gusts) from precipitation/snowfall days



### --- Question 8 --- ###

#using 'boot' package
#variance explained by the 1st PC on training data
prop_var_pc1 <- (res_pca$sdev[1]^2) / sum(res_pca$sdev^2)
cat("Proportion of variance explained by PC1:", round(prop_var_pc1, 3), "\n")

#Bootstrap procedure on training data
#prcomp (SVD-based PCA) for numerical stability
boot_pca_pc1 <- function(data, indices) {
  #Run PCA on the resampled data
  res <- tryCatch(
    prcomp(data[indices, ], scale. = TRUE),  #stable PCA via SVD
    error = function(e) return(NULL)
  )
  if (is.null(res)) return(NA)  # skip invalid bootstrap samples
  return(res$sdev[1]^2 / sum(res$sdev^2))  # proportion of variance explained by PC1
}


# Run bootstrap (1000 resamples)
set.seed(123)
fit_boot <- boot(data = X_train_df, statistic = boot_pca_pc1, R = 1000)

# Store bootstrap results
boot_pc1 <- na.omit(fit_boot$t)

#95% bootstrap confidence interval
ci_pc1 <- quantile(boot_pc1, c(0.025, 0.975))
cat("95% Bootstrap CI for variance explained by PC1:",
    round(ci_pc1[1], 3), "-", round(ci_pc1[2], 3), "\n")

par(mfrow = c(1, 2))
#Histogram for bootstrap distribution
hist(boot_pc1, breaks = 20, col = "skyblue", border = "white",
     main = "Bootstrap CI for PC1 Variance Explained",
     xlab = "Proportion of Variance (PC1)", las = 1)
abline(v = ci_pc1, col = "darkgreen", lwd = 2, lty = 2)
abline(v = prop_var_pc1, col = "red", lwd = 2)
legend("topright", legend = c("Observed (Train)", "95% CI"),
       col = c("red", "darkgreen"), lwd = 2, lty = c(1, 2))

#Boxplot for all bootstrapped proportions
boxplot(boot_pc1, col = "beige", main = "Boxplot of Bootstrapped PC1 Variance",
        ylab = "Proportion of Variance Explained", las = 1)

par(mfrow = c(1, 1))

#variables best explained by PC1
loadings_pc1 <- res_pca$loadings[, 1] 
abs_loadings_pc1 <- abs(loadings_pc1)
var_explained_pc1 <- sort(abs_loadings_pc1, decreasing = TRUE)

cat("\nVariables best explained by PC1:\n")
print(round(var_explained_pc1, 3))

### --- Question 9 --- ###
# Principal Component Regression (PCR) with 3 chosen components

#fitting PCR model allowing up to 3 components
set.seed(123)
pcr_model <- pcr(
  y_train ~ ., 
  data = as.data.frame(X_train_df), 
  scale = TRUE, 
  ncomp = 5,              
  validation = "none"
)

# Summary
summary(pcr_model)

#Predict on training and test (using 3 components, as chosen before)
y_pred_pcr_train <- predict(pcr_model, ncomp = 3, newdata = X_train_df)
y_pred_pcr_test  <- predict(pcr_model, ncomp = 3, newdata = X_test_df)

#RMSE
rmse_pcr_train <- sqrt(mean((y_train - y_pred_pcr_train)^2))
rmse_pcr_test  <- sqrt(mean((y_test - y_pred_pcr_test)^2))

cat("PCR RMSE (Train, 3 comps):", round(rmse_pcr_train, 3), "\n")
cat("PCR RMSE (Test, 3 comps):",  round(rmse_pcr_test, 3), "\n")


### --- Question 10 --- ###
# Benchmark: Multiple Linear Regression (OLS)

lm_model <- lm(y_train ~ ., data = as.data.frame(X_train_df))
summary(lm_model)

y_pred_lm_train <- predict(lm_model, newdata = X_train_df)
y_pred_lm_test  <- predict(lm_model, newdata = X_test_df)

rmse_lm_train <- sqrt(mean((y_train - y_pred_lm_train)^2))
rmse_lm_test  <- sqrt(mean((y_test - y_pred_lm_test)^2))

cat("OLS RMSE (Train):", round(rmse_lm_train, 3), "\n")
cat("OLS RMSE (Test):",  round(rmse_lm_test, 3), "\n")


### --- Question 11 --- ###
# Compare PCR vs OLS

comparison <- data.frame(
  Model = c("PCR (3 comps)", "OLS"),
  RMSE_Train = c(round(rmse_pcr_train, 3), round(rmse_lm_train, 3)),
  RMSE_Test  = c(round(rmse_pcr_test, 3),  round(rmse_lm_test, 3))
)
cat("\nModel Performance Comparison:\n")
print(comparison)


### --- Question 12 --- ###
# Sensitivity check: one fewer (2) and one more (4) components

y_pred_pcr_test_minus <- predict(pcr_model, ncomp = 2, newdata = X_test_df)
y_pred_pcr_test_plus  <- predict(pcr_model, ncomp = 4, newdata = X_test_df)

#RMSE
rmse_pcr_test_minus <- sqrt(mean((y_test - y_pred_pcr_test_minus)^2))
rmse_pcr_test_plus  <- sqrt(mean((y_test - y_pred_pcr_test_plus)^2))

#results
sensitivity_table <- data.frame(
  Model = c("PCR (2 comps)", "PCR (3 comps, baseline)", "PCR (4 comps)"),
  RMSE_Test = round(c(rmse_pcr_test_minus, rmse_pcr_test, rmse_pcr_test_plus), 3)
)

cat("\nPCR Sensitivity Analysis:\n")
print(sensitivity_table)

### --- Question 13 --- ###
#actual and predicted values for both models
results_df <- data.frame(
  Actual   = y_test,
  PCR_Pred = as.numeric(y_pred_pcr_test),
  OLS_Pred = as.numeric(y_pred_lm_test)
)

#test observations divided into 10 equally sized groups based on actual max temperature
results_df$Group <- cut(
  results_df$Actual,
  breaks = quantile(results_df$Actual, probs = seq(0, 1, 0.1)),
  include.lowest = TRUE,
  labels = 1:10
)

#RMSE per temperature group for both models
rmse_by_group <- results_df %>%
  group_by(Group) %>%
  summarise(
    RMSE_PCR = sqrt(mean((Actual - PCR_Pred)^2)),
    RMSE_OLS = sqrt(mean((Actual - OLS_Pred)^2))
  )


print(rmse_by_group)

#group-wise RMSE comparison
plot(
  as.numeric(rmse_by_group$Group), rmse_by_group$RMSE_PCR,
  type = "b", col = "red", pch = 19, lty = 1,
  ylim = range(c(rmse_by_group$RMSE_PCR, rmse_by_group$RMSE_OLS)),
  xlab = "Temperature Group (1 = coldest, 10 = hottest)",
  ylab = "RMSE",
  main = "Prediction Error by Temperature Group"
)
lines(as.numeric(rmse_by_group$Group), rmse_by_group$RMSE_OLS, type = "b", col = "blue", pch = 17)
legend("topright", legend = c("PCR (3 comps)", "OLS"), col = c("red", "blue"), pch = c(19, 17), lty = 1)

