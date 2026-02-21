# Install once if needed:
# install.packages(c("readxl", "dplyr", "poLCA"))

library(readxl)
library(dplyr)
library(poLCA)
setwd("D:/Parcel Locker Project")
file.exists("LCCA _coded.xlsx") 
# 1) Load coded data (assumes first sheet, all items already 1–5 aligned)
df <- read_excel("LCCA _coded.xlsx")

# 2) Select the LCCA variables (here: all columns; change if needed)
items <- names(df)       # or: c("Q1", "Q2", ...)

# 3) Convert to factors for poLCA (handles categorical/ordinal)
lcca_df <- df %>% mutate(across(all_of(items), ~ factor(.x, ordered = TRUE)))

# 4) Build the poLCA formula: cbind(item1, item2, ...) ~ 1
f <- as.formula(paste("cbind(", paste(items, collapse = ","), ") ~ 1"))

# 5) Fit models with varying class counts and compare BIC
set.seed(123)
ks <- 2:6
models <- lapply(ks, function(k) poLCA(f, data = lcca_df, nclass = k, nrep = 20, verbose = FALSE))
fits <- data.frame(
  classes = ks,
  BIC = sapply(models, `[[`, "bic"),
  AIC = sapply(models, `[[`, "aic"),
  logLik = sapply(models, `[[`, "llik")
)
print(fits)

# 6) Pick best by lowest BIC (change to AIC if you prefer)
best_idx <- which.min(fits$BIC)
best <- models[[best_idx]]
cat("Selected classes:", ks[best_idx], "\n")

# 7) Inspect results
best$P          # class proportions
best$probs      # item response probabilities by class
head(best$posterior)  # per-respondent class probabilities

# 8) Add class assignments to the data and save
df_with_class <- bind_cols(df, class = best$predclass)
write.csv(df_with_class, "lcca_classes.csv", row.names = FALSE)
