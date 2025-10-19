#extracting Preis et al and JSE top 40 keywords from GT
devtools::install_github("PMassicotte/gtrendsR",force=TRUE)
devtools::session_info()
library(gtrendsR)
library(dplyr)
library(tidyr)

#full list of keywords 
cat_prev <- c(
  "Debt", "Returns", "Oil", "Stocks", "Bonds", "Opportunity", "Inflation", "Economics", "Metals",
  "Colour", "Religion", "Gold", "Revenue", "Risk", "Derivatives", "Money", "Consume",
  "Markets", "Profit", "Health", "Unemployment", "Investment", "Chance", "Leverage", "Growth",
  "Buy", "Credit", "Loss", "Dividend", "Portfolio", "Hedge", "Culture", "Restaurant", "Cash",
  "Earnings", "Dow Jones", "Short selling", "Energy", "Housing", "Banking", "Politics", "Gains",
  "Stock market", "Tourism", "Cancer", "Finance", "Transaction", "Headlines", "Financial markets",
  "Labour", "Present", "Rich", "Environment", "Crisis", "Sell", "World", "Default", "Trader", "Lifestyle", "Greed")
  
cat_comp <- c("Anglo America", "Reinet Investments", "BHP", "OUTsurance Holdings", "Harmony Gold Mining Company", 
              "FirstRand", "Prosus", "Old Mutual", "Valterra Platinum","Vodacom Group", "Investec", "Sasol", 
              "MTN Group", "Pepkor", "Anheuser-Busch Inbev SA", "Nedbank Group", "Mr Price Group", "Remgro", 
              "Nepi Rockcastle", "Discovery", "Sanlam", "Mondi", "Sibanye Stillwater", "Absa Group", "Bidvest Group", 
              "Standard Bank Group", "Bid Corporation Ltd", "Richemont", "Woolworths Holdings","Clicks Group", 
              "Shoprite Holdings", "Impala Platinum", "Anglogold Ashanti", "Aspen Pharmacare", "Gold Fields", 
              "British American Tobacco", "Northam Platinum Ltd", "Capitec Bank Holdings", "Naspers", "Growthpoint Properties")

cat_random<- c("Soccer", "Notebook", "Movies", "Oil price", "Wireless", "Happy", "Deposit",
  "Server", "Fund", "Computer", "Golf", "Foreign exchange", "Tennis", "Insurance", "Legislator", 
  "Bond", "Singing", "Soft ball", "Capital", "President")


###########################################################################
#this is creating a function that will be applied to all three groups of words
fetch_trends_group <- function(keywords, start_date, end_date, geo = "ZA") {
  all_trends_list <- list()
  fetch_failed <- c(0)
  
  for (kw in keywords) {
    cat("Fetching:", kw, "\n")
    
    trend_data <- tryCatch({
      results <- gtrends(keyword = kw, geo = "ZA", time = "2016-02-29 2020-02-29")$interest_over_time
    }, 
    error = function(e) {
      cat("No data for:", kw, "\n")
      fetch_failed[length(fetch_failed) + 1] <<- kw
      NULL
    })
    
    all_trends_list[[kw]] <- trend_data
  }
  
# Combine successful extractions
successful_df <- bind_rows(all_trends_list)
successful_df$keyword <- as.character(successful_df$keyword)

# Placeholder for failed keywords if needed 
if(length(fetch_failed) > 0) {
date_seq <- seq.Date(from = as.Date("2016-02-29"), to = as.Date("2020-02-29"), by = "week")
placeholder_df <- bind_rows(lapply(fetch_failed, function(kw) {
  tibble(
    date = date_seq,
    hits = NA,
    keyword = as.character(kw),
    geo = "ZA",
    gprop = "web",
    category = 0
  )
}))
}
else {placeholder_df <- tibble(date = as.Date(character()),
                               keyword = character(),
                               hits = character())}
  
# Combine successful + failed
all_trends_df <- bind_rows(successful_df, placeholder_df)
return(all_trends_df)}


###########################################################################
#extract data for each group using the function created 
# also convert each group into a wide dataframe 
#export each group to excel to manually extract data for terms that didnt have data

library(writexl)

#****
prev_data <- fetch_trends_group(cat_prev, "2016-02-29", "2020-02-29")

wide_prev <- prev_data %>%
  dplyr::mutate(
    week = lubridate::floor_date(date, unit = "week", week_start = 7),
    hits = suppressWarnings(as.numeric(gsub("<", "", hits)))
  ) %>%
  dplyr::select(week, keyword, hits) %>%
  tidyr::pivot_wider(names_from = keyword, values_from = hits) %>%
  dplyr::arrange(week)

write_xlsx(wide_prev, "wide_prev.xlsx")
#then import back

wide_prev <- wide_prev[-c(1,2), ]

#****
comp_data <- fetch_trends_group(cat_comp, "2016-02-29", "2020-02-29")

wide_comp <- comp_data %>%
  dplyr::mutate(
    week = lubridate::floor_date(date, unit = "week", week_start = 7),
    hits = suppressWarnings(as.numeric(gsub("<", "", hits)))
  ) %>%
  dplyr::select(week, keyword, hits) %>%
  tidyr::pivot_wider(names_from = keyword, values_from = hits) %>%
  dplyr::arrange(week)

write_xlsx(wide_comp, "wide_comp.xlsx")
#then import back


#****
random_data <- fetch_trends_group(cat_random, "2016-02-29", "2020-02-29")

wide_random <- random_data %>%
  dplyr::mutate(
    week = lubridate::floor_date(date, unit = "week", week_start = 7),
    hits = suppressWarnings(as.numeric(gsub("<", "", hits)))
  ) %>%
  dplyr::select(week, keyword, hits) %>%
  tidyr::pivot_wider(names_from = keyword, values_from = hits) %>%
  dplyr::arrange(week)

write_xlsx(wide_random, "wide_random.xlsx")
#then import back


###########################################################################
#descriptive analysis on each group of keywords and alsi returns
#import alsi return excel file
library(moments)
library(lubridate)
library(tseries) 
library(tibble)

#aligning dates 
ALSI_returns <- ALSI_returns %>%
  mutate(
    Date = as.Date(Date),
    week = floor_date(Date + days(2), unit = "week", week_start = 7)
  ) %>%
  filter(!is.na(Log_returns)) %>%              # drop the first NA return
  select(week, ALSI = Log_returns) %>%
  distinct()


#Build one index per group (row-means)
prev_idx_df   <- data.frame(week = wide_prev$week,
                            prev_idx   = rowMeans(wide_prev[-1],   na.rm = TRUE))
comp_idx_df   <- data.frame(week = wide_comp$week,
                            comp_idx   = rowMeans(wide_comp[-1],   na.rm = TRUE))
random_idx_df <- data.frame(week = wide_random$week,
                            random_idx = rowMeans(wide_random[-1], na.rm = TRUE))


descriptive_stats <- function(x) {
  x <- as.numeric(x); x <- x[is.finite(x)]
  n <- length(x)
   c(
    Mean     = mean(x, na.rm = TRUE),
    SD       = sd(x, na.rm = TRUE),
    Skewness = skewness(x, na.rm = TRUE),
    Kurtosis = kurtosis(x, na.rm = TRUE),
    Min      = if (n) min(x) else NA_real_,
    Q25      = if (n) unname(stats::quantile(x, 0.25, names = FALSE)) else NA_real_,
    Median   = if (n) stats::median(x) else NA_real_,
    Q75      = if (n) unname(stats::quantile(x, 0.75, names = FALSE)) else NA_real_,
    Max      = if (n) max(x) else NA_real_,
    JB_pval  = jarque.bera.test(x)$p.value
  )
}

stats_tbl <- rbind(
  Prev   = descriptive_stats(prev_idx_df$prev_idx),
  Comp   = descriptive_stats(comp_idx_df$comp_idx),
  Random = descriptive_stats(random_idx_df$random_idx),
  ALSI = descriptive_stats(ALSI_returns$ALSI)
)

#export the table 
stats_tbl <- stats_tbl |>
  as.data.frame() |>
  t() |>
  as.data.frame(check.names = FALSE) |>
  rownames_to_column("Statistic")   # rows = stats, columns = groups

write_xlsx(list("Descriptive stats" = stats_tbl), "descriptive stats.xlsx")


###############################################################################
library(ggplot2)
install.packages("patchwork")
library(patchwork)

#correlation plot and scatterplot 
combined_df <- list(prev_idx_df, comp_idx_df, random_idx_df, ALSI_returns) |>
  Reduce(function(x, y) dplyr::inner_join(x, y, by = "week"), x = _)

#correlation plot 
corr_tbl <- tibble::tibble(
  group = c("Prev (60)", "Comp (40)", "Random (20)"),
  corr  = c(cor(combined_df$prev_idx, combined_df$ALSI, use = "complete.obs"),
            cor(combined_df$comp_idx, combined_df$ALSI, use = "complete.obs"),
            cor(combined_df$random_idx, combined_df$ALSI, use = "complete.obs"))
)


p_corr <- ggplot(corr_tbl, aes(x = group, y = corr)) +
  geom_col() +
  geom_text(aes(label = sprintf("%.2f", corr)), vjust = -0.4, size = 3.8) +
  labs(title = "Correlation with ALSI Returns", x = NULL, y = "Pearson r") +
  ylim(min(-1, min(corr_tbl$corr) - 0.1), max(1, max(corr_tbl$corr) + 0.1)) +
  theme_minimal(base_size = 12) +
  theme(plot.title = element_text(face = "bold"))


#scatter plots
p_prev <- ggplot(combined_df, aes(x = prev_idx, y = ALSI)) +
  geom_point(alpha = 0.7) +
  geom_smooth(method = "lm", se = FALSE) +
  labs(title = "Prev (60) vs ALSI", x = "Prev mean index", y = "ALSI return") +
  theme_minimal(base_size = 12)

p_comp <- ggplot(combined_df, aes(x = comp_idx, y = ALSI)) +
  geom_point(alpha = 0.7) +
  geom_smooth(method = "lm", se = FALSE) +
  labs(title = "Comp (40) vs ALSI", x = "Comp mean index", y = "ALSI return") +
  theme_minimal(base_size = 12)
 
p_rand <- ggplot(combined_df, aes(x = random_idx, y = ALSI)) +
  geom_point(alpha = 0.7) +
  geom_smooth(method = "lm", se = FALSE) +
  labs(title = "Random (20) vs ALSI", x = "Random mean index", y = "ALSI return") +
  theme_minimal(base_size = 12)

final_plot <- p_corr + p_prev + p_comp + p_rand +
  plot_layout(ncol = 2, heights = c(1, 1)) +
  plot_annotation(title = "Keyword Groups vs JSE ALSI Returns",
                  theme = theme(plot.title = element_text(face = "bold", size = 14)))

print(final_plot)


###############################################################################
#testing for stationarity 

adf_test <- function(x, name) {
  x <- x[is.finite(x)]
  k <- floor((length(x) - 1)^(1/3))                 # lag rule (same as tseries default)
  tt <- adf.test(x, alternative = "stationary", k = k)
  tibble(
    Series      = name,
    N           = length(x),
    Lag_k       = k,
    DF_stat     = unname(tt$statistic),             # Dickey–Fuller statistic
    p_value     = tt$p.value,
    Decision_5pct = ifelse(tt$p.value < 0.05, "Reject H0 (stationary)",
                         "Fail to reject H0 (unit root)")
  )
}

adf_tbl <- bind_rows(
  adf_test(prev_idx_df$prev_idx,   "Prev index"),
  adf_test(comp_idx_df$comp_idx,   "Comp index"),
  adf_test(random_idx_df$random_idx,"Random index"),
  adf_test(ALSI_returns$ALSI,        "ALSI returns")    # include if you tested ALSI too
) %>% mutate(across(c(DF_stat, p_value), ~round(.x, 4)))

adf_tbl

write_xlsx(adf_tbl, "adf tests.xlsx")


###############################################################################
#optimal lag value for granger testing 
library(vars)
library(lmtest)

lag.max   <- 14
indices   <- c("prev_idx","comp_idx","random_idx")

#creating a function
aic_lag <- function(y, x, lag.max = 14, type = "const"){
  Z <- na.omit(cbind(y, x))
  VARselect(Z, lag.max = lag.max, type = type)$selection["AIC(n)"]
}

lag_summary <- data.frame(
  index   = indices,
  aic_lag_value = sapply(indices, function(ix) aic_lag(combined_df$ALSI, combined_df[[ix]], lag.max))
)
print(lag_summary)

#export lag summary to excel
write_xlsx(lag_summary, "optimal lag.xlsx")


###############################################################################
#Granger testing 
library(lmtest)

#testing is prev granger cause alsi
grangertest(ALSI ~ prev_idx, order = 5, data = combined_df)
#testing if alsi granger cause prev
grangertest(prev_idx ~ ALSI, order = 5, data = combined_df)

#testing if comp granger cause alsi
grangertest(ALSI ~ comp_idx, order = 2, data = combined_df)
#testing if alsi granger cause comp
grangertest(comp_idx ~ ALSI, order = 2, data = combined_df)

#testing if random granger cause alsi
grangertest(ALSI ~ random_idx, order = 1, data = combined_df)
#testing if alsi granger cause random
grangertest(random_idx ~ ALSI, order = 1, data = combined_df)


#putting all the results into one dataframe
lags <- c(prev_idx = 5, comp_idx = 2, random_idx = 1)

# loop through indices and directions
results <- lapply(names(lags), function(ix) {
lag_val <- lags[[ix]]
  
# index → ALSI
gt1 <- grangertest(ALSI ~ get(ix), order = lag_val, data = combined_df)
# ALSI → index
gt2 <- grangertest(get(ix) ~ ALSI, order = lag_val, data = combined_df)
  
data.frame(
    index     = ix,
    direction = c(paste(ix, "→ ALSI"), paste("ALSI →", ix)),
    lag_used  = lag_val,
    F_stat    = c(unname(gt1$F[2]), unname(gt2$F[2])),
    p_value   = c(unname(gt1$`Pr(>F)`[2]), unname(gt2$`Pr(>F)`[2]))
  )
})

granger_results <- do.call(rbind, results)
print(granger_results)

write_xlsx(granger_results, "granger results.xlsx")


  