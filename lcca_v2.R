# Install once:
# install.packages(c("readxl","dplyr","poLCA"))

library(readxl)
library(dplyr)
library(poLCA)

setwd("D:/Parcel Locker Project")

# 1) Load coded data (first sheet)
df <- read_excel("LCCA2_coded.xlsx")

# 2) Keep all five variables for this run
items <- names(df)   # or specify a subset: c("mode","freq","time_min","station","ac_cost")

# 3) Convert to ordered factors where appropriate
ordered_vars <- c("mode","freq","time_min","station")  # ac_cost left numeric
df_lcca <- df %>%
  mutate(across(all_of(ordered_vars), ~ factor(.x, ordered = TRUE)))

# 4) Remove rows with any missing item
df_lcca <- df_lcca %>% filter(if_all(all_of(items), ~ !is.na(.)))

# 5) Build formula and fit 2–6 classes
f <- as.formula(paste("cbind(", paste(items, collapse = ","), ") ~ 1"))
set.seed(123)
ks <- 2:6
models <- lapply(ks, function(k) poLCA(f, data = df_lcca, nclass = k, nrep = 20, verbose = FALSE))
fits <- data.frame(classes = ks,
                   BIC = sapply(models, `[[`, "bic"),
                   AIC = sapply(models, `[[`, "aic"),
                   logLik = sapply(models, `[[`, "llik"))
print(fits)

# 6) Select best by lowest BIC
best_k <- ks[which.min(fits$BIC)]
best <- models[[which.min(fits$BIC)]]
cat("Selected classes:", best_k, "\n")

# 7) Inspect
best$P          # class proportions
best$probs      # item response probs by class
head(best$posterior)

# 8) Save class assignments
df_out <- bind_cols(df_lcca, class = best$predclass)
write.csv(df_out, "lcca2_classes.csv", row.names = FALSE)
