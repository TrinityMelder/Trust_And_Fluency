> # =========================
> # Packages
> # =========================
> install_if_missing <- function(pkgs){
+     to_install <- pkgs[!pkgs %in% rownames(installed.packages())]
+     if(length(to_install)) install.packages(to_install)
+ }
> install_if_missing(c("readxl", "dplyr", "psych", "tidyr"))
> 
> library(readxl)
> library(dplyr)
> library(psych)
> library(tidyr)
> 
> # =========================
> # Load data
> # =========================
> df_raw <- read_excel("/Users/trinitymelder/Downloads/trust_all.xls")
>                                                                                                    
> # =========================
> # Define columns
> # =========================
> id_col   <- "id"
> cond_col <- "score"              # Button vs NoButton
> item_cols <- paste0("Q", 1:14)   # Q1..Q14
> 
> # Reverse-coded items (EDIT if needed)
> reverse_items <- c("Q9", "Q11", "Q14")
> 
> # =========================
> # Reverse coding for 0–1 scale
> # =========================
> reverse_0_1 <- function(x) {
+     ifelse(is.na(x), NA, 1 - as.numeric(x))
+ }
> 
> # =========================
> # Score items
> # =========================
> df_scored <- df_raw %>%
+     mutate(across(all_of(item_cols), as.numeric)) %>%
+     mutate(across(all_of(reverse_items), reverse_0_1))
> 
> # =========================
> # Sanity checks
> # =========================
> cat("\n=== Range check (should all be between 0 and 1) ===\n")

=== Range check (should all be between 0 and 1) ===
> print(
+     df_scored %>%
+         summarise(across(all_of(item_cols),
+                          list(min = ~min(.x, na.rm = TRUE),
+                               max = ~max(.x, na.rm = TRUE))))
+ )
# A tibble: 1 × 28
  Q1_min Q1_max Q2_min Q2_max Q3_min Q3_max Q4_min Q4_max Q5_min Q5_max Q6_min Q6_max Q7_min Q7_max
   <dbl>  <dbl>  <dbl>  <dbl>  <dbl>  <dbl>  <dbl>  <dbl>  <dbl>  <dbl>  <dbl>  <dbl>  <dbl>  <dbl>
1      0      1      0      1      0      1      0      1      0      1      0      1      0      1
# ℹ 14 more variables: Q8_min <dbl>, Q8_max <dbl>, Q9_min <dbl>, Q9_max <dbl>, Q10_min <dbl>,
#   Q10_max <dbl>, Q11_min <dbl>, Q11_max <dbl>, Q12_min <dbl>, Q12_max <dbl>, Q13_min <dbl>,
#   Q13_max <dbl>, Q14_min <dbl>, Q14_max <dbl>
> 
> # =========================
> # 1) Cronbach's alpha (overall)
> # =========================
> items_mat <- df_scored %>% select(all_of(item_cols))
> 
> alpha_all <- psych::alpha(items_mat, check.keys = FALSE)
Number of categories should be increased  in order to count frequencies. 
> cat("\n=== Cronbach's alpha (ALL participants, 14 items) ===\n")

=== Cronbach's alpha (ALL participants, 14 items) ===
> print(alpha_all$total)
 raw_alpha std.alpha   G6(smc) average_r      S/N        ase      mean        sd  median_r
 0.9431842   0.94317 0.9766709 0.5424291 16.59635 0.01501415 0.4895238 0.2398593 0.5076043
> 
> # =========================
> # 2) McDonald's omega (overall)
> # =========================
> items_complete <- items_mat %>% drop_na()
> 
> cat("\n=== McDonald's omega (ALL participants, complete cases) ===\n")

=== McDonald's omega (ALL participants, complete cases) ===
> if(nrow(items_complete) < 30) {
+     cat("Omega skipped: too few complete cases (", nrow(items_complete), ")\n", sep="")
+ } else {
+     omega_all <- psych::omega(items_complete, nfactors = 1)
+     cat("omega_total:", omega_all$omega.tot, "\n")
+ }
Omega_h for 1 factor is not meaningful, just omega_t
omega_total: 0.9483286 
Warning message:
In schmid(m, nfactors, fm, digits, rotate = rotate, n.obs = n.obs,  :
  Omega_h and Omega_asymptotic are not meaningful with one factor
> 
> # =========================
> # 3) Create composite trust score (mean of 14 items)
> # =========================
> df_scored <- df_scored %>%
+     rowwise() %>%
+     mutate(trust_overall = mean(c_across(all_of(item_cols)), na.rm = TRUE)) %>%
+     ungroup()
> 
> cat("\n=== Composite trust_overall summary ===\n")

=== Composite trust_overall summary ===
> print(summary(df_scored$trust_overall))
   Min. 1st Qu.  Median    Mean 3rd Qu.    Max. 
0.06429 0.39286 0.48214 0.48952 0.59821 0.92857 
> 
> # =========================
> # 4) Reliability by condition
> # =========================
> cat("\n=== Cronbach's alpha by condition ===\n")

=== Cronbach's alpha by condition ===
> df_scored %>%
+     group_by(.data[[cond_col]]) %>%
+     group_modify(~{
+         x_items <- .x %>% select(all_of(item_cols))
+         a <- psych::alpha(x_items, check.keys = FALSE)
+         tibble(
+             n = nrow(x_items),
+             alpha_raw = a$total$raw_alpha,
+             alpha_std = a$total$std.alpha
+         )
+     }) %>%
+     print()
Number of categories should be increased  in order to count frequencies. 
Number of categories should be increased  in order to count frequencies. 
# A tibble: 2 × 4
# Groups:   score [2]
  score        n alpha_raw alpha_std
  <chr>    <int>     <dbl>     <dbl>
1 Button      15     0.946     0.947
2 NoButton    15     0.934     0.934
> 
> # =========================
> # 5) Quick check of group sizes
> # =========================
> cat("\n=== Group sizes ===\n")

=== Group sizes ===
> print(table(df_scored[[cond_col]]))

  Button NoButton 
      15       15 
