# Smoke test: re-run Part I Model 3 from the stored Part I panel.
# Target: -0.889989, N = 18,324, 3,054 counties x 6 elections.
suppressPackageStartupMessages({library(data.table); library(fixest)})
p <- as.data.table(readRDS("01_raw/part1/Code/panel_final.rds"))
iv <- p[year >= 2000][, `:=`(post_2012 = as.integer(year >= 2012))][
  , `:=`(trade_shock_post = trade_shock * post_2012,
         trade_instrument_post = trade_instrument * post_2012)]
m <- feols(dem_two_party_share ~ poverty_rate + median_income + pop_density +
             college_share + pct_nh_white + pct_black + pct_hispanic + median_age |
             fips + year | trade_shock_post ~ trade_instrument_post,
           data = iv, cluster = ~fips)
cat("coef:", sprintf("%.6f", coef(m)["fit_trade_shock_post"]),
    " N:", nobs(m), " counties:", uniqueN(iv[obs(m)]$fips), "\n")
cat("state-clustered p:", sprintf("%.4f", pvalue(summary(m, cluster = ~state))["fit_trade_shock_post"]), "\n")
