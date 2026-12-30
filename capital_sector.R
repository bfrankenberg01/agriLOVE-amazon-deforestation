# capital_sector.R
# Domestic monopoly producer of capital goods with endogenous price and in-house innovation.

capital_sector_f <- function(){

    # 1) Technology update: B_t is determined before production/investment decisions in t
    #    using R&D financed out of profits earned in t-1.
    if(t == 2){
        B_cap[t,p] <<- B_cap[t-1,p]
        cap_RD[t,p] <<- 0
        cap_innovators[t,p] <<- 0
    } else {
        base_B <- B_cap[t-1,p]
        prev_revenue <- cap_revenues[t-1,p]
        if(is.na(prev_revenue) || !is.finite(prev_revenue) || prev_revenue< 0) prev_revenue <- 0
        
        cap_RD[t,p] <<- phi_RD_K * prev_revenue
        
        prob_access <- 1 - exp(-zeta_RD_K * cap_RD[t,p])
        prob_access <- max(0, min(1, prob_access))
        
        access_innovation <- rbinom(1, 1, prob_access)
        cap_innovators[t,p] <<- access_innovation
        
        if(access_innovation == 1){
            beta_draw <- rbeta(1, shape1 = B_alpha, shape2 = B_beta)
            gain_draw <- B_gain_min + beta_draw * (B_gain_max - B_gain_min)
            
            if(is.na(gain_draw) || !is.finite(gain_draw)) gain_draw <- 0
            
            B_cap[t,p] <<- base_B * (1 + gain_draw)
        } else {
            B_cap[t,p] <<- base_B
        }
    }
    
    if(is.na(B_cap[t,p]) || !is.finite(B_cap[t,p]) || B_cap[t,p] <= 1e-8){
        B_cap[t,p] <<- max(B_cap_init, 1e-8)
    }


    if(is.na(B_cap[t,p]) || !is.finite(B_cap[t,p]) || B_cap[t,p] <= 1e-8) B_cap[t,p] <<- max(B_cap_init, 1e-8)

    # 2) Price of capital good sold in period t
    cap_unit_cost[t,p] <<- wage[t-1,p] / B_cap[t,p]
    if(is.na(cap_unit_cost[t,p]) || !is.finite(cap_unit_cost[t,p]) || cap_unit_cost[t,p] <= 1e-8) cap_unit_cost[t,p] <<- 1e-8

    rK[t,p] <<- (1 + mu_cap) * cap_unit_cost[t,p]
    if(is.na(rK[t,p]) || !is.finite(rK[t,p]) || rK[t,p] <= 1e-8) rK[t,p] <<- 1e-8

    # placeholders to be filled after farms place investment orders
    cap_investment_demand[t,p] <<- 0
    cap_revenues[t,p] <<- 0
    cap_profit[t,p] <<- 0
    cap_labor[t,p] <<- 0
}

capital_sector_settle_f <- function(){
    agg_I <- sum(I_order[,,t,p], na.rm = TRUE)
    if(is.na(agg_I) || !is.finite(agg_I) || agg_I < 0) agg_I <- 0

    cap_investment_demand[t,p] <<- agg_I
    cap_revenues[t,p] <<- rK[t,p] * agg_I

    unit_cost <- cap_unit_cost[t,p]
    if(is.na(unit_cost) || !is.finite(unit_cost) || unit_cost < 0) unit_cost <- 0

    variable_cost <- unit_cost * agg_I
    cap_profit[t,p] <<- cap_revenues[t,p] - variable_cost

    if(B_cap[t,p] > 1e-8){
        cap_labor[t,p] <<- agg_I / B_cap[t,p]
    } else {
        cap_labor[t,p] <<- 0
    }
}
