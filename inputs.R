# inputs.R
# Endogenous capital-good price + desired K/L choice + partial depreciation + one-period delivery lag.

inputs_f <- function(){

    # -----------------------------
    # 1) Update wage (rK is already set by capital_sector_f at the beginning of t)
    # -----------------------------
    wage[t,p] <<- wage[t-1,p] * (1 + prod_growth) * (1 + eps_wage * wage_shock)

    # Refresh capital-good price using the current wage and pre-determined B_t
    cap_unit_cost[t,p] <<- wage[t,p] / max(B_cap[t,p], 1e-8)
    rK[t,p] <<- (1 + mu_cap) * cap_unit_cost[t,p]
    if(is.na(rK[t,p]) || !is.finite(rK[t,p]) || rK[t,p] <= 1e-8) rK[t,p] <<- 1e-8

    # -----------------------------
    # 2) Common desired K/L ratio (same logic as before, now with endogenous rK)
    # -----------------------------
    denom_rk <- rK[t,p]
    if(is.na(denom_rk) || denom_rk <= 1e-8) denom_rk <- 1e-8
    numer_w <- wage[t,p]
    if(is.na(numer_w) || numer_w <= 1e-8) numer_w <- 1e-8

    Ratio[t,p] <<- (numer_w / denom_rk) * ((1-alpha)/alpha) # MUDAR ISSO PARA COBB DOUGLAS FOC
    if(is.na(Ratio[t,p]) || !is.finite(Ratio[t,p]) || Ratio[t,p] < 0) Ratio[t,p] <<- 0

    cap_share_total <- wealth_buffer

    # -----------------------------
    # 3) Firm loop: expected demand -> desired inputs -> available capital -> investment order
    # -----------------------------
    for(z in 1:dim(existing_producers)[1]){

        property <- which(world[,,t,p] == z, arr.ind = TRUE)
        if(nrow(property) == 0){
            p_unfilled_demand[z,t,p]     <<- 0
            p_unfilled_demand_lab[z,t,p] <<- 0
            p_L[z,t,p]                   <<- 0
            p_K[z,t,p]                   <<- 0
            p_K_avail[z,t,p]             <<- 0
            p_K_desired[z,t,p]           <<- 0
            p_I[z,t,p]                   <<- 0
            next
        }

        if(t == 2){
            p_unfilled_demand[z,t,p]     <<- 0
            p_unfilled_demand_lab[z,t,p] <<- 0
        }

        demand_z_last <- demand[t-1,p] * mkt_share[z,t-1,p]

        if(t != 2){
            if(!is.na(p_output[z,t-1,p]) && p_output[z,t-1,p] > 0){
                p_unfilled_demand[z,t,p] <<- (demand_z_last - p_output[z,t-1,p]) / p_output[z,t-1,p]
            } else {
                p_unfilled_demand[z,t,p] <<- 0
            }

            if(!is.na(p_pot_output[z,t-1,p]) && p_pot_output[z,t-1,p] > 0){
                p_unfilled_demand_lab[z,t,p] <<- (demand_z_last - p_pot_output[z,t-1,p]) / p_pot_output[z,t-1,p]
            } else {
                p_unfilled_demand_lab[z,t,p] <<- 0
            }
        } ## Unfilled demand

        expected_demand_z_t <- demand_z_last
        if(is.na(expected_demand_z_t) || !is.finite(expected_demand_z_t) || expected_demand_z_t < 0){
            expected_demand_z_t <- 0
        }

        out_prev <- output[,,t-1,p][property]
        s_out <- sum(out_prev, na.rm = TRUE)

        if(!is.na(s_out) && s_out > 0){
            w <- out_prev / s_out
            w[is.na(w)] <- 0
            sw <- sum(w)
            if(sw > 0) w <- w / sw else w <- rep(1 / nrow(property), nrow(property))
        } else {
            w <- rep(1 / nrow(property), nrow(property))
        }

        exp_cell <- expected_demand_z_t * w

        ratio_tp <- Ratio[t,p]
        if(is.na(ratio_tp) || ratio_tp < 0) ratio_tp <- 0

        for(ip in 1:nrow(property)){
            il <- property[ip, "row"]
            ik <- property[ip, "col"]

            exp_demand[il,ik,t,p] <<- exp_cell[ip]

            th <- theta[il,ik,t,p]
            if(is.na(th) || th <= 0) th <- 1e-8
            
            # productive capital available this period: only depreciated stock inherited from t-1
            K_prev <- K[il,ik,t-1,p]
            if(is.na(K_prev) || !is.finite(K_prev) || K_prev < 0) K_prev <- 0
            
            K_a <- (1 - delta_K) * K_prev
            if(is.na(K_a) || !is.finite(K_a) || K_a < 0) K_a <- 0
            K_a <- min(K_a, K_max)
            
            # short-run labor choice conditional on installed capital
            L_prod <- 0
            if(!is.na(exp_cell[ip]) && exp_cell[ip] > 0 && th > 0 && K_a > 0){
                L_prod <- (exp_cell[ip] / (th * (K_a ^ (1 - alpha)))) ^ (1 / alpha)
            }
            if(is.na(L_prod) || !is.finite(L_prod) || L_prod < 0) L_prod <- 0
            L_prod <- min(L_prod, max_labor)
            
            # long-run desired capital based on target capital-labor ratio
            K_des <- ratio_tp * L_prod
            if(is.na(K_des) || !is.finite(K_des) || K_des < 0) K_des <- 0
            K_des <- min(K_des, K_max)
            
            I_des <- gamma_K*max(0, K_des - K_a)
            
            K_avail[il,ik,t,p] <<- K_a
            K_desired[il,ik,t,p] <<- K_des
            I_order[il,ik,t,p] <<- I_des
            L[il,ik,t,p] <<- L_prod
            K[il,ik,t,p] <<- K_a + I_des
        }

        pL <- sum(L[,,t,p][property], na.rm = TRUE)
        pK_av <- sum(K_avail[,,t,p][property], na.rm = TRUE)
        pK_des <- sum(K_desired[,,t,p][property], na.rm = TRUE)
        pI <- sum(I_order[,,t,p][property], na.rm = TRUE)
        pK_end <- sum(K[,,t,p][property], na.rm = TRUE)

        if(t == 2){
            if(is.na(pL) || !is.finite(pL) || pL <= 0) pL <- p_L[z,t-1,p]
            if(is.na(pK_end) || !is.finite(pK_end) || pK_end < 0) pK_end <- p_K[z,t-1,p]
        }

        wealth_z_last <- p_wealth[z,t-1,p]
        if(is.na(wealth_z_last) || !is.finite(wealth_z_last) || wealth_z_last <= 0){
            prop_last <- which(world[,,t-1,p] == z, arr.ind = TRUE)
            if(nrow(prop_last) > 0) wealth_z_last <- sum(wealth[,,t-1,p][prop_last], na.rm = TRUE) else wealth_z_last <- 0
        }

        cap_spend <- cap_share_total * wealth_z_last
        if(is.na(cap_spend) || !is.finite(cap_spend) || cap_spend < 0) cap_spend <- 0

        total_spend <- wage[t,p] * pL + rK[t,p] * pI

        if(t == 2 && cap_spend <= 0){
            cap_spend <- total_spend
            if(is.na(cap_spend) || !is.finite(cap_spend) || cap_spend < 0) cap_spend <- 0
        }

        if(!is.na(total_spend) && total_spend > cap_spend && total_spend > 0){
            scale <- cap_spend / total_spend
            if(is.na(scale) || !is.finite(scale) || scale < 0) scale <- 0

            for(ip in 1:nrow(property)){
                il <- property[ip, "row"]
                ik <- property[ip, "col"]

                L[il,ik,t,p] <<- L[il,ik,t,p] * scale
                K_desired[il,ik,t,p] <<- K_avail[il,ik,t,p] + (K_desired[il,ik,t,p] - K_avail[il,ik,t,p]) * scale
                I_order[il,ik,t,p] <<- max(0, I_order[il,ik,t,p] * scale)
                K[il,ik,t,p] <<- K_avail[il,ik,t,p] + I_order[il,ik,t,p]
            }

            pL <- sum(L[,,t,p][property], na.rm = TRUE)
            pK_av <- sum(K_avail[,,t,p][property], na.rm = TRUE)
            pK_des <- sum(K_desired[,,t,p][property], na.rm = TRUE)
            pI <- sum(I_order[,,t,p][property], na.rm = TRUE)
            pK_end <- sum(K[,,t,p][property], na.rm = TRUE)
        }

        p_L[z,t,p] <<- pL
        p_K_avail[z,t,p] <<- pK_av
        p_K_desired[z,t,p] <<- pK_des
        p_I[z,t,p] <<- pI
        p_K[z,t,p] <<- pK_end
    }
}
