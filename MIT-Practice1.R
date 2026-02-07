############################################################
# UNSW-NB15 DATASET
# DESCRIPTIVE STATISTICS AND VISUALISATION IN R
# (PURE R SCRIPT – COPY & RUN)
# Prepared for MIVA MIT Quantitative Methods Students
# Instructor: Prof. Olawale Awe
##########################################################
# ----------------------------
# 1. SETUP
# ----------------------------

install_if_missing <- function(pkgs) {
  new_pkgs <- pkgs[!pkgs %in% rownames(installed.packages())]
  if (length(new_pkgs) > 0) install.packages(new_pkgs, dependencies = TRUE)
}

pkgs <- c("tidyverse", "janitor", "skimr")
install_if_missing(pkgs)

library(tidyverse)
library(janitor)
library(skimr)

set.seed(92)

# ----------------------------
# 2. DOWNLOAD DATA
# ----------------------------

dir.create("data", showWarnings = FALSE)

train_url <- "https://raw.githubusercontent.com/Nir-J/ML-Projects/master/UNSW-Network_Packet_Classification/UNSW_NB15_training-set.csv"
train_path <- "data/UNSW_NB15_training-set.csv"

if (!file.exists(train_path)) {
  download.file(train_url, train_path, mode = "wb")
}

# ----------------------------
# 3. LOAD DATA
# ----------------------------

unsw <- read_csv(train_path, show_col_types = FALSE) %>%
  clean_names()
unsw = unsw[,-1]

# -----------------------------------------
# a. BASIC STRUCTURE
# -----------------------------------------

dim(unsw)            # number of rows and columns
names(unsw)          # variable names
str(unsw)            # structure: types and first values
glimpse(unsw)        # tidyverse-friendly structure

# -----------------------------------------
# b. FIRST LOOK AT DATA
# -----------------------------------------

head(unsw)           # first 6 rows
tail(unsw)           # last 6 rows

# -----------------------------------------
# c. VARIABLE TYPES
# -----------------------------------------

sapply(unsw, class)  # class of each variable

# -----------------------------------------
# d. SUMMARY STATISTICS (BASE R)
# -----------------------------------------

summary(unsw)

# -----------------------------------------
# e. DETAILED DESCRIPTIVE SUMMARY (RECOMMENDED)
# -----------------------------------------

skim(unsw)

# -----------------------------------------
# f. MISSING VALUES SUMMARY
# -----------------------------------------

unsw %>%
  summarise(across(everything(), ~sum(is.na(.)))) %>%
  pivot_longer(everything(),
               names_to = "variable",
               values_to = "missing_values") %>%
  arrange(desc(missing_values))

# -----------------------------------------
# g. NUMERICAL VARIABLES ONLY
# -----------------------------------------

unsw %>%
  select(where(is.numeric)) %>%
  summary()

# -----------------------------------------
# h. CATEGORICAL VARIABLES ONLY
# -----------------------------------------

unsw %>%
  select(where(is.factor) | where(is.character)) %>%
  summarise(across(everything(), ~n_distinct(.)))

# -----------------------------------------
# i. TARGET VARIABLE DESCRIPTION (IF PRESENT)
# -----------------------------------------

if ("label" %in% names(unsw)) {
  table(unsw$label)
  prop.table(table(unsw$label))
}

if ("attack_cat" %in% names(unsw)) {
  table(unsw$attack_cat)
}

# -----------------------------------------
# j. DATASET DESCRIPTION SNAPSHOT
# -----------------------------------------

tibble(
  rows = nrow(unsw),
  columns = ncol(unsw),
  numeric_vars = sum(sapply(unsw, is.numeric)),
  categorical_vars = sum(sapply(unsw, is.factor) | sapply(unsw, is.character))
)
# ----------------------------
# 4. TARGET VARIABLE
# ----------------------------

unsw <- unsw %>%
  mutate(label = factor(label,
                        levels = c(0, 1),
                        labels = c("Normal", "Attack")))

if ("attack_cat" %in% names(unsw)) {
  unsw$attack_cat <- as.factor(unsw$attack_cat)
}

# ----------------------------
# 5. CLASS DISTRIBUTION
# ----------------------------

unsw %>%
  count(label) %>%
  mutate(percent = round(100 * n / sum(n), 2))

ggplot(unsw, aes(label, fill = label)) +
  geom_bar() +
  labs(title = "Normal vs Attack Traffic",
       y = "Count",
       x = "Traffic Type") +
  theme_minimal() +
  guides(fill = "none")

# ----------------------------
# 6. MISSING VALUES
# ----------------------------

unsw %>%
  summarise(across(everything(), ~sum(is.na(.)))) %>%
  pivot_longer(everything(),
               names_to = "variable",
               values_to = "missing") %>%
  arrange(desc(missing)) %>%
  head(10)

# ----------------------------
# 7. GLOBAL DESCRIPTIVE STATISTICS
# ----------------------------

skim(unsw)

# ----------------------------
# 8. NUMERICAL VARIABLES
# ----------------------------

num_vars <- unsw %>%
  select(where(is.numeric)) %>%
  names()

unsw %>%
  group_by(label) %>%
  summarise(across(all_of(num_vars),
                   list(mean = mean,
                        median = median,
                        sd = sd,
                        iqr = IQR),
                   na.rm = TRUE),
            .groups = "drop")

# ----------------------------
# 9. HISTOGRAMS (SKEWED DATA)
# ----------------------------

key_numeric <- intersect(num_vars,
                         c("dur", "sbytes", "dbytes",
                           "spkts", "dpkts",
                           "sload", "dload"))

unsw %>%
  select(label, all_of(key_numeric)) %>%
  pivot_longer(-label) %>%
  ggplot(aes(value, fill = label)) +
  geom_histogram(bins = 50,
                 alpha = 0.6,
                 position = "identity") +
  facet_wrap(~name, scales = "free") +
  labs(title = "Histograms of Key Network Metrics",
       x = "Value",
       y = "Frequency") +
  theme_minimal()

# ----------------------------
# 10. BOXPLOTS (OUTLIERS & DISPERSION)
# ----------------------------

unsw %>%
  select(label, all_of(key_numeric)) %>%
  pivot_longer(-label) %>%
  ggplot(aes(label, value, fill = label)) +
  geom_boxplot(outlier.alpha = 0.2) +
  facet_wrap(~name, scales = "free_y") +
  labs(title = "Boxplots: Normal vs Attack Traffic",
       x = "Traffic Type",
       y = "Value") +
  theme_minimal() +
  guides(fill = "none")

# ----------------------------
# 11. CATEGORICAL VARIABLES
# ----------------------------

cat_vars <- intersect(names(unsw),
                      c("proto", "service", "state"))

for (v in cat_vars) {
  print(
    ggplot(unsw, aes(.data[[v]], fill = label)) +
      geom_bar(position = "fill") +
      coord_flip() +
      labs(title = paste("Proportion of", v, "by Class"),
           x = v,
           y = "Proportion") +
      theme_minimal()
  )
}

# ----------------------------
# 12. ATTACK CATEGORY DISTRIBUTION
# ----------------------------

if ("attack_cat" %in% names(unsw)) {
  
  unsw %>%
    filter(label == "Attack") %>%
    count(attack_cat, sort = TRUE)
  
  ggplot(unsw %>% filter(label == "Attack"),
         aes(attack_cat, fill = attack_cat)) +
    geom_bar() +
    coord_flip() +
    labs(title = "Attack Categories in UNSW-NB15",
         x = "Attack Type",
         y = "Count") +
    theme_minimal() +
    guides(fill = "none")
}

# ----------------------------
# 13. RELATIONSHIPS BETWEEN VARIABLES
# ----------------------------

if (all(c("sbytes", "dbytes") %in% names(unsw))) {
  ggplot(unsw, aes(sbytes, dbytes, color = label)) +
    geom_point(alpha = 0.3) +
    scale_x_log10() +
    scale_y_log10() +
    labs(title = "Source Bytes vs Destination Bytes",
         x = "Source Bytes (log scale)",
         y = "Destination Bytes (log scale)") +
    theme_minimal()
}

# ----------------------------
# 14. CORRELATION ANALYSIS
# ----------------------------
library(corrplot)
cor_data <- unsw %>%
  select(all_of(num_vars)) %>%
  sample_n(5000)

cor_matrix <- cor(cor_data, use = "pairwise.complete.obs")

p=cor_matrix[1:10, 1:10]
corrplot(p)

# ----------------------------
# 15. INTERPRETATION NOTES (COMMENTS)
# ----------------------------

# - Network traffic variables are highly skewed
# - Median and IQR are often more informative than mean
# - Attack traffic shows higher variability
# - Certain protocols and services are attack-prone
# - Visualization reveals structure before modeling

############################################################
#
############################################################
# UNSW-NB15: INFERENTIAL TESTS (t-tests, ANOVA, Chi-square)
# Copy-paste into a single .R script and run
# Assumes your data frame is named: unsw
############################################################

# ---- Packages ----
install_if_missing <- function(pkgs) {
  new_pkgs <- pkgs[!pkgs %in% rownames(installed.packages())]
  if (length(new_pkgs) > 0) install.packages(new_pkgs, dependencies = TRUE)
}
install_if_missing(c("tidyverse", "janitor", "rstatix", "car", "effectsize"))

library(tidyverse)
library(janitor)
library(rstatix)
library(car)
library(effectsize)

# ---- Safety checks ----
stopifnot(exists("unsw"))
stopifnot("label" %in% names(unsw))

# Ensure label is a factor with 2 levels for t-tests
unsw <- unsw %>%
  mutate(label = as.factor(label)) %>%
  mutate(label = fct_drop(label))

# If your label is 0/1, you can map it like this (optional):
# unsw <- unsw %>% mutate(label = factor(label, levels = c(0,1), labels = c("Normal","Attack")))

# Quick look at class counts
table(unsw$label)
prop.table(table(unsw$label))

############################################################
# 1) TWO-SAMPLE t-TESTS (Normal vs Attack) ON NUMERIC FEATURES
############################################################

# Choose numeric variables you want to test (use common UNSW-NB15 fields if present)
num_candidates <- c("dur", "sbytes", "dbytes", "spkts", "dpkts", "sload", "dload")
num_vars <- intersect(names(unsw), num_candidates)

# If none of the common ones exist, fall back to all numeric columns (may be many)
if (length(num_vars) == 0) {
  num_vars <- unsw %>% select(where(is.numeric)) %>% names()
}

# Helper: run t-test + Welch t-test decision + effect size (Cohen's d)
run_ttest <- function(df, y, group = "label") {
  d <- df %>% select(all_of(c(group, y))) %>% drop_na()
  # Levene test for equal variances (helps decide Student vs Welch)
  lev_p <- tryCatch(car::leveneTest(as.formula(paste(y, "~", group)), data = d)$`Pr(>F)`[1],
                    error = function(e) NA_real_)
  equal_var <- ifelse(!is.na(lev_p) && lev_p >= 0.05, TRUE, FALSE)
  
  # t-test
  tt <- t.test(as.formula(paste(y, "~", group)), data = d, var.equal = equal_var)
  
  # Effect size (Cohen's d)
  # (uses pooled SD by default; for unequal variances, still gives a useful magnitude)
  es <- effectsize::cohens_d(as.formula(paste(y, "~", group)), data = d)
  
  tibble(
    variable = y,
    n = nrow(d),
    levene_p = lev_p,
    var_equal_used = equal_var,
    mean_g1 = mean(d[[y]][d[[group]] == levels(d[[group]])[1]], na.rm = TRUE),
    mean_g2 = mean(d[[y]][d[[group]] == levels(d[[group]])[2]], na.rm = TRUE),
    t = unname(tt$statistic),
    df = unname(tt$parameter),
    p_value = tt$p.value,
    conf_low = tt$conf.int[1],
    conf_high = tt$conf.int[2],
    cohens_d = es$Cohens_d[1]
  )
}

ttest_results <- map_dfr(num_vars, ~run_ttest(unsw, .x))
ttest_results %>% arrange(p_value) %>% print(n = 30)

# Optional: adjust p-values for multiple testing (FDR)
ttest_results <- ttest_results %>%
  mutate(p_adj_fdr = p.adjust(p_value, method = "fdr")) %>%
  arrange(p_adj_fdr)

ttest_results %>% select(variable, p_value, p_adj_fdr, cohens_d, levene_p, var_equal_used) %>% print(n = 30)

############################################################
# 2) NON-PARAMETRIC ALTERNATIVE: WILCOXON (MANN-WHITNEY) TEST
############################################################

run_wilcox <- function(df, y, group = "label") {
  d <- df %>% select(all_of(c(group, y))) %>% drop_na()
  wt <- wilcox.test(as.formula(paste(y, "~", group)), data = d, exact = FALSE)
  tibble(
    variable = y,
    n = nrow(d),
    W = unname(wt$statistic),
    p_value = wt$p.value
  )
}

wilcox_results <- map_dfr(num_vars, ~run_wilcox(unsw, .x)) %>% arrange(p_value)
wilcox_results %>% head(20)

############################################################
# 3) ONE-WAY ANOVA (MULTI-GROUP) USING attack_cat (IF PRESENT)
############################################################

# ANOVA needs a grouping variable with 3+ levels
if ("attack_cat" %in% names(unsw)) {
  
  unsw <- unsw %>%
    mutate(attack_cat = as.factor(attack_cat)) %>%
    mutate(attack_cat = fct_drop(attack_cat))
  
  # Use only attack records for attack category comparisons
  attack_only <- unsw %>% filter(label == levels(label)[2]) %>% drop_na(attack_cat)
  
  # Pick ONE numeric outcome for ANOVA demo (choose a common feature if present)
  y_anova <- intersect(c("dur", "sbytes", "dbytes", "spkts", "dpkts"), names(attack_only))
  if (length(y_anova) == 0) y_anova <- intersect(names(attack_only), attack_only %>% select(where(is.numeric)) %>% names())
  y_anova <- y_anova[1]
  
  message("ANOVA outcome variable chosen: ", y_anova)
  
  # --- Assumption checks ---
  # Normality of residuals (Shapiro on residuals; sample may be large so this becomes very sensitive)
  # Homogeneity of variance (Levene test)
  
  # Fit ANOVA
  aov_fit <- aov(as.formula(paste(y_anova, "~ attack_cat")), data = attack_only)
  summary(aov_fit)
  
  # Levene test (variance equality)
  car::leveneTest(as.formula(paste(y_anova, "~ attack_cat")), data = attack_only)
  
  # Shapiro test on residuals (NOTE: for big n, almost always significant; use plots too)
  shapiro.test(sample(residuals(aov_fit), size = min(5000, length(residuals(aov_fit)))))
  
  # Effect size (eta squared)
  effectsize::eta_squared(aov_fit)
  
  # --- Post-hoc comparisons (Tukey HSD) ---
  TukeyHSD(aov_fit)
  
  # --- Visual: boxplot by attack category ---
  ggplot(attack_only, aes(x = attack_cat, y = .data[[y_anova]])) +
    geom_boxplot(outlier.alpha = 0.2) +
    coord_flip() +
    labs(title = paste("Attack Category Comparison:", y_anova),
         x = "Attack Category", y = y_anova) +
    theme_minimal()
  
  ############################################################
  # 4) NON-PARAMETRIC ALTERNATIVE TO ANOVA: KRUSKAL-WALLIS
  ############################################################
  kw <- kruskal.test(as.formula(paste(y_anova, "~ attack_cat")), data = attack_only)
  kw
  
  # Pairwise Wilcoxon (post-hoc) with FDR correction
  pairwise.wilcox.test(attack_only[[y_anova]], attack_only$attack_cat, p.adjust.method = "fdr")
}

############################################################
# 5) CHI-SQUARE TESTS FOR CATEGORICAL ASSOCIATION
# Example: Is proto/service/state associated with label?
############################################################

cat_candidates <- c("proto", "service", "state")
cat_vars <- intersect(names(unsw), cat_candidates)

run_chisq <- function(df, x, y = "label") {
  d <- df %>% select(all_of(c(x, y))) %>% drop_na()
  # Convert to factors
  d[[x]] <- as.factor(d[[x]])
  d[[y]] <- as.factor(d[[y]])
  tab <- table(d[[x]], d[[y]])
  
  # If very large tables, chisq may warn about expected counts; still ok for exploration
  ct <- suppressWarnings(chisq.test(tab))
  
  # Effect size: Cramer's V
  cv <- effectsize::cramers_v(tab)
  
  tibble(
    variable = x,
    rows = nrow(tab),
    chisq = unname(ct$statistic),
    df = unname(ct$parameter),
    p_value = ct$p.value,
    cramers_v = cv$Cramers_v
  )
}

if (length(cat_vars) > 0) {
  chisq_results <- map_dfr(cat_vars, ~run_chisq(unsw, .x)) %>% arrange(p_value)
  chisq_results
} else {
  message("No proto/service/state found in this dataset version.")
}

############################################################
# 6) OPTIONAL: QUICK REPORT TABLE (TOP RESULTS)
############################################################

# Top t-test differences (by adjusted p-value)
ttest_results %>%
  select(variable, p_value, p_adj_fdr, cohens_d, mean_g1, mean_g2) %>%
  arrange(p_adj_fdr) %>%
  head(15)

# Top chi-square associations (if computed)
if (exists("chisq_results")) {
  chisq_results %>% arrange(p_value) %>% head(10)
}

