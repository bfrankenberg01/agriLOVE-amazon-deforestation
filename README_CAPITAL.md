
# Capital Extension (AgriLOVE)

This patch adds a simple per-period **capital** (K) channel consistent with your spec:

**Production (cell level):**
\[ Y_{it} = \theta_{it} L_{it}^{\alpha} + \sigma_{it} K_{it}^{\beta} \]

**Sigma (cell capital productivity):** \( \sigma_{it} = x_t \cdot \sigma_{i,t-1} \), with \( x_t \sim U(x_{low}, x_{high}) = U(0.99, 1.01) \).

**Firm-level capital choice:**
\[ K_{zt}^{\*} = \kappa_0 (1 + \epsilon_K \cdot \max(0, \text{p\_unfilled\_demand}_{z,t-1})) \]
subject to the budget constraint
\[ K_{zt} \le \eta_{cap} \cdot \frac{p\_wealth_{z,t-1}}{r^k_t} \]

**Allocation to cells:**
\[ K_{it} = \min\left( K_{zt} \cdot \frac{\sigma_{it}}{\sum_{(i,k) \in z} \sigma_{it}}\ ,\ K^{max} \right) \]

**Costs:** Capital is paid at rental/price \( r^k_t \). At cell level Total Cost now includes \( r^k_t K_{it} \).
We also add a diagnostic share `cap_share_cost`.

## New/edited files
- `flags.R`: adds `flag_capital` (default 1).
- `parameters.R`: adds `beta_cap, kappa_0, epsilon_K, eta_cap, K_max, sigma_init, rk_init, x_low, x_high` (all set to 10 except the shock bounds per your spec).
- `declarations.R`: declares arrays `sigma`, `K`, `rK`, `cap_share_cost`, `p_K`.
- `initialization.R`: initializes `sigma` (t=1) for non-forest cells and `rK[1,]` (equals `rk_init`).
- `capital.R` (new): defines `capital_f()` to update `sigma`, compute `K_zt`, and allocate `K_it`.
- `main.R`: sources `capital.R` and calls `capital_f()` after `hire_f()`.
- `rd.R`: uses the new production function, and adds `rK * K` to `cost`.
- `profit.R`: adds `rK * K` to `tot_cost` and records `cap_share_cost`.

## Order of execution (per period t)
1. `preliminary_f()`
2. `hire_f()` → computes `p_unfilled_demand[z,t,p]` using t-1
3. `capital_f()` → evolves `sigma`, chooses `K_zt` (uses `p_unfilled_demand[z,t-1,p]`), allocates `K_it`, sets `rK[t,p]`
4. Cell loop `rd_f()` → computes `pot_output`, `output`, unit `cost`
5. `production_f()` → aggregates to producer level
6. `market_f()` → sets prices and sales
7. Cell loop `profit_f()` then `p_profit_f()`

## Notes
- Capital fully **depreciates** each period (no stock carries over).
- Capital is **imported**; `rK` is exogenous. We set `rK[t,p]` constant unless you change it.
- All new parameters are set to **10** as placeholders (per your request). Adjust in `parameters.R`.

