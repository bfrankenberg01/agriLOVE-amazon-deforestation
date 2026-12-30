# Perform R&D, assign price and productivites of lands, computes soil degradation
rd_f <- function(){
    # -----------------------------
    # Forest / wasteland
    # -----------------------------
    if(world[i,k,t,p]==0 | world[i,k,t,p]==9999){
        RDint[i,k,t,p]      <<- 0
        price_land[i,k,t,p] <<- price_forest
        theta[i,k,t,p]      <<- theta_forest
        return(invisible(NULL))
    }
    
    # -----------------------------
    # Sanitize lagged variables used in logic
    # -----------------------------
    s_prev <- sales[i,k,t-1,p]
    if(is.na(s_prev) || !is.finite(s_prev)) s_prev <- 0
    
    rev_prev <- revenues[i,k,t-1,p]
    if(is.na(rev_prev) || !is.finite(rev_prev)) rev_prev <- 0
    
    # -----------------------------
    # Innovation takes place
    # -----------------------------
    if(s_prev <= 0){
        RDint[i,k,t,p]  <<- 0
    }else{
        RDint[i,k,t,p]  <<- rev_prev * rd_effort
        
        if((flag_conv_tax==3) & (t>ergodic_trans)){
            if(agri[i,k,t,p]==1){
                tax[i,k,t,p]    <<- rev_prev * rd_effort * conv_tax
                RDint[i,k,t,p]  <<- (rev_prev * rd_effort) - tax[i,k,t,p]
            }
        }
        
        if((flag_conv_tax==4) & (t>ergodic_trans)){
            if(agri[i,k,t,p]==2){
                subs[i,k,t,p]   <<- rev_prev * rd_effort * conv_tax
                RDint[i,k,t,p]  <<- (rev_prev * rd_effort) + subs[i,k,t,p]
            }
        }
    }
    
    # scaling must not divide by 0/NA
    max_RD <- max(RDint[,,t-1,p], na.rm=TRUE)
    if(is.na(max_RD) || !is.finite(max_RD) || max_RD <= 0) max_RD <- 1
    RD_scaling[i,k,t,p] <<- RDint[i,k,t-1,p] / max_RD
    if(is.na(RD_scaling[i,k,t,p]) || !is.finite(RD_scaling[i,k,t,p]) || RD_scaling[i,k,t,p] < 0) RD_scaling[i,k,t,p] <<- 0
    
    innovate <- exp(-iota * RD_scaling[i,k,t,p])
    if(rbernoulli(1, 1-innovate) == TRUE){
        innovators[t,p] <<- innovators[t,p] + 1
        if(agri[i,k,t,p] == 1){
            gain[i,k,t,p] <<- (rbeta(1,2,2) * (abs(theta_max) + abs(theta_min))) + theta_min
        }else{
            gain[i,k,t,p] <<- (rbeta(1,2,2) * (abs(theta_max*(1-agri_growth_penalty)) + abs(theta_min))) + theta_min
        }
    }else{
        gain[i,k,t,p] <<- 0
    }
    
    # Adoption decision: compare private vs public innovation gain
    if(flag_public_lab == 1 & t > ergodic_trans){
        if(gain_public[t,p] > gain[i,k,t,p]){
            gain[i,k,t,p] <<- gain_public[t,p]
        }
    }
    # -----------------------------
    # Imitation takes place
    # -----------------------------
    if(flag_imit==1){
        
        if(s_prev <= 0){
            IMint[i,k,t,p]  <<- 0
        }else{
            # sales used as quantity proxy in original; keep structure but safe
            fp_prev <- food_price[t-1,p]
            if(is.na(fp_prev) || !is.finite(fp_prev) || fp_prev < 0) fp_prev <- 0
            IMint[i,k,t,p]  <<- s_prev * fp_prev * imit_effort
        }
        
        max_IM <- max(IMint[,,t-1,p], na.rm=TRUE)
        if(is.na(max_IM) || !is.finite(max_IM) || max_IM <= 0) max_IM <- 1
        IM_scaling[i,k,t,p] <<- IMint[i,k,t-1,p] / max_IM
        if(is.na(IM_scaling[i,k,t,p]) || !is.finite(IM_scaling[i,k,t,p]) || IM_scaling[i,k,t,p] < 0) IM_scaling[i,k,t,p] <<- 0
        
        imitation <- exp(-iota * IM_scaling[i,k,t,p])
        
        if(rbernoulli(1, 1-innovate) == TRUE){
            imitators[t,p]  <<- imitators[t,p] + 1
            neighb          <<- get_close_cells(world[,,t,p], i, k, 1)
            
            conv_neighb     <<- neighb[which(agri[,,t,p][neighb] == 1),,drop=FALSE]
            sust_neighb     <<- neighb[which(agri[,,t,p][neighb] == 2),,drop=FALSE]
            
            if(agri[i,k,t,p]==1){
                if(nrow(conv_neighb) > 0){
                    IMM[i,k,t,p] <<- max(theta[,,t-1,p][conv_neighb], na.rm=TRUE)
                }else{
                    IMM[i,k,t,p] <<- theta[i,k,t-1,p]
                }
            }else{
                if(nrow(sust_neighb) > 0){
                    IMM[i,k,t,p] <<- max(theta[,,t-1,p][sust_neighb], na.rm=TRUE)
                }else{
                    IMM[i,k,t,p] <<- theta[i,k,t-1,p]
                }
            }
            
            if(!is.finite(IMM[i,k,t,p]) || is.na(IMM[i,k,t,p])) IMM[i,k,t,p] <<- theta[i,k,t-1,p]
            if(IMM[i,k,t,p] < theta[i,k,t-1,p]) IMM[i,k,t,p] <<- theta[i,k,t-1,p]
            
        }else{
            IMM[i,k,t,p] <<- theta[i,k,t-1,p]
        }
        
    }else{
        IMM[i,k,t,p] <<- theta[i,k,t-1,p]
    }
    
    # -----------------------------
    # compute losses and land prices
    # -----------------------------
    if(agri[i,k,t,p] == 1){
        
        unshocked_price_land[i,k,t,p] <<- unshocked_price_land[i,k,t-1,p] * (1+prod_growth)
        temp_price <- unshocked_price_land[i,k,t,p] * (1 + rnorm(1,0,price_land_var))
        
        denom_owner <- sum(world[,,t,p] == world[i,k,t,p])
        if(is.na(denom_owner) || denom_owner <= 0) denom_owner <- 1
        
        price_land[i,k,t,p] <<- (temp_price*(1-sharable_cost_frac)) + ((sharable_cost_frac*temp_price)/denom_owner)
        
        if(no_land_degradation!=1 & t>ergodic_trans){
            if(land_degr_flag==1){
                pos_loss[i,k,t,p] <<- pos_loss[i,k,t-1,p] + 1
                loss[i,k,t,p]     <<- gen_logis(pos_loss[i,k,t,p], a=lower_asymp, k=upper_asymp_conv, b=growth_conv, m=start_time_conv, v=asymp_asym_conv)
            }else{
                # keep your original convention but safe
                if(t-deg_t>=2){
                    loss[i,k,t,p] <<- lambda * mean(output[i,k,(t:(t-deg_t)),p], na.rm=TRUE)
                }else{
                    loss[i,k,t,p] <<- lambda * mean(output[i,k,(t:(t-2)),p], na.rm=TRUE)
                }
                if(!is.finite(loss[i,k,t,p]) || is.na(loss[i,k,t,p])) loss[i,k,t,p] <<- 0
            }
        }else{
            loss[i,k,t,p] <<- 0
        }
    }
    
    if(agri[i,k,t,p] == 2){
        
        unshocked_price_land[i,k,t,p] <<- unshocked_price_land[i,k,t-1,p] * (1+prod_growth)
        temp_price <- unshocked_price_land[i,k,t,p] * (1 + rnorm(1,0,price_land_var))
        
        denom_owner <- sum(world[,,t,p] == world[i,k,t,p])
        if(is.na(denom_owner) || denom_owner <= 0) denom_owner <- 1
        
        price_land[i,k,t,p] <<- (temp_price*(1-sharable_cost_frac)) + ((sharable_cost_frac*temp_price)/denom_owner)
        
        if(no_land_degradation!=1 & t>ergodic_trans){
            if(land_degr_flag==1){
                if(pos_loss[i,k,t-1,p] > 0){
                    pos_loss[i,k,t,p] <<- pos_loss[i,k,t-1,p] - 1
                    loss[i,k,t,p]     <<- -gen_logis(pos_loss[i,k,t,p], a=lower_asymp, k=upper_asymp_conv, b=growth_conv, m=start_time_conv, v=asymp_asym_conv)
                }else{
                    pos_loss[i,k,t-1,p] <<- 0
                    loss[i,k,t,p]       <<- 0
                }
            }else{
                loss[i,k,t,p] <<- 0
            }
        }else{
            loss[i,k,t,p] <<- 0
        }
    }
    
    # -----------------------------
    # theta band (unchanged logic, but safe on max)
    # -----------------------------
    property <- which(world[,,t,p] == world[i,k,t,p], arr.ind = TRUE)
    if(nrow(property) > 1){
        pip <- which.max(theta[,,t-1,p][property])
        best_cell <- t(as.matrix(property[pip,]))
        if(!all(best_cell == c(i,k)) & !any(world[best_cell[1,"row"], best_cell[1,"col"], 1:t, p] == 0)){
            theta_band[i,k,t,p] <<- theta[,,t-1,p][best_cell]
        }else{
            theta_band[i,k,t,p] <<- theta[i,k,t-1,p]
        }
    }else{
        theta_band[i,k,t,p] <<- theta[i,k,t-1,p]
    }
    
    # -----------------------------
    # Compute actual land productivity
    # -----------------------------
    theta[i,k,t,p] <<- (1-mu_imit - mu_band) * theta[i,k,t-1,p] * (1-theta_lost[i,k,t-1,p]) +
        gain[i,k,t,p] + mu_imit * IMM[i,k,t,p] + mu_band * theta_band[i,k,t,p] - loss[i,k,t,p]
    
    if(!is.finite(theta[i,k,t,p]) || is.na(theta[i,k,t,p])) theta[i,k,t,p] <<- 1
    if(theta[i,k,t,p] < 1) theta[i,k,t,p] <<- 1
    
    invisible(NULL)
}
