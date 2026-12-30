# Changes to make rK grow like wage

- **parameters.R**: Added parameter `eps_rK <- 0.10` below `eps_wage` to control sensitivity of rK to shocks.
- **preliminary.R**: Added rK dynamic update block after wage update: rK[t,p] follows (1+prod_growth)*(1+eps_rK*rK_shock), where rK_shock is the log growth of aggregate K.
- **capital.R**: Adjusted 'rK path' to avoid carrying forward rK here. Now it only initializes at t==1 if missing and leaves dynamics to preliminary.R.
- **declarations.R**: Updated rK comment to 'endogenous path set in preliminary'.
- **data_wrangling.R**: Added rK_tidy and included it in the time-series merge (data_t).
- **report.Rmd**: Appended a plot chunk for rK over time based on data_t.
