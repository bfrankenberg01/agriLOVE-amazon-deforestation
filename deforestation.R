deforestation_f <- function(){
    if(flag_deforestation==1 & t > 50){
        
        forests_coord <<- which(world[,,t,p]==0, arr.ind = TRUE)
        
        if(nrow(forests_coord)!=0){
            
            for(o in 1:nrow(forests_coord)){
                
                if(rbernoulli(1,deforestation_prob)==1){
                    
                    for_i         <<- forests_coord[o,"row"]
                    for_k         <<- forests_coord[o,"col"]
                    
                    forest_neighb <<- get_close_cells(world[,,t,p],for_i,for_k,1)
                    conv_neighb   <<- forest_neighb[which(agri[,,t,p][forest_neighb] == 1),,drop=FALSE]
                    
                    if(nrow(conv_neighb)!=0 & t > ud_mean_time){
                        
                        conv_neighb     <<- cbind(conv_neighb, rep(0, nrow(conv_neighb)))
                        colnames(conv_neighb)[3] <<- "deforester"
                        
                        for(oc in 1:nrow(conv_neighb)){
                            z_loc <- world[conv_neighb[oc,"row"], conv_neighb[oc,"col"], t, p]
                            mean_ud_loc <- mean(p_unfilled_demand[z_loc, t:(t-ud_mean_time), p])
                            
                            if(mean_ud_loc > 0){
                                conv_neighb[oc,"deforester"] <<- rbernoulli(1, 1 - exp(-def_rho*mean_ud_loc))
                            }
                        }
                        
                        pot_deforester <<- conv_neighb[conv_neighb[,"deforester"]==1,(1:2), drop=FALSE]
                        
                        if(nrow(pot_deforester)!=0){
                            
                            def_id     <<- pot_deforester[sample(1:nrow(pot_deforester),1),,drop=FALSE]
                            deforester <<- world[,,t,p][def_id]
                            
                            # ---------------------------------------------------------
                            # Payoff test (always evaluated; terms depend on flags)
                            # ---------------------------------------------------------
                            
                            if(!exists("flag_land_types")) flag_land_types <- 0
                            
                            if(isTRUE(flag_land_types == 1)){
                                type <- land_type[for_i, for_k, p]
                                if(is.na(type)) type <- 2L
                                
                                cost_clear <- switch(as.character(type),
                                                     "1" = price_deforestation_private,
                                                     "2" = price_deforestation_nd,
                                                     "3" = price_deforestation_demarcated,
                                                     price_deforestation_nd)
                            } else {
                                cost_clear <- price_deforestation
                            }
                            if(is.na(cost_clear) || !is.finite(cost_clear)) cost_clear <- 0
                            
                            # Firm cells and mean profit per cell at t-1 (proxy for expected profit of a new converted cell)
                            firm_cells <- which(world[,,t,p]==deforester, arr.ind = TRUE)
                            
                            mean_pi_cell <- 0
                            if(nrow(firm_cells)>0){
                                mean_pi_cell <- mean(profit[,,t-1,p][firm_cells], na.rm = TRUE)
                                if(is.na(mean_pi_cell) || !is.finite(mean_pi_cell)) mean_pi_cell <- 0
                            }
                            
                            # Gain from the candidate cell (based on firm mean per-cell profit at t-1)
                            gain_cell <- expected_gain_psi * deforest_gain_window * mean_pi_cell
                            if(is.na(gain_cell) || !is.finite(gain_cell)) gain_cell <- 0
                            
                            # -------- NEW: compute firm_pi locally (t-1), consistent with enforcement_f --------
                            firm_pi <- if(exists("p_profit")) p_profit[deforester, t-1, p] else NA
                            if(is.na(firm_pi) || is.infinite(firm_pi)){
                                firm_pi <- if(nrow(firm_cells)>0) sum(profit[,,t-1,p][firm_cells], na.rm = TRUE) else 0
                            }
                            if(is.na(firm_pi) || is.infinite(firm_pi)) firm_pi <- 0
                            
                            # -------- PATCHED: Expected fine (only if flag_enforcement == 1) --------
                            # Interpret Prob_enf_* as per-period inspection probability; convert to probability of being
                            # caught within the enforcement window T_win: p_catch = 1 - (1 - prob_enf)^T_win
                            expected_fine <- 0
                            if(exists("flag_enforcement") && isTRUE(flag_enforcement == 1)){
                                
                                if(isTRUE(flag_land_types == 1)){
                                    # fallbacks (if any missing)
                                    if(!exists("Prob_enforcement")) Prob_enforcement <- 0
                                    if(!exists("T_enforcement"))    T_enforcement    <- 0
                                    
                                    if(!exists("Prob_enf_private"))    Prob_enf_private    <- Prob_enforcement
                                    if(!exists("Prob_enf_nd"))         Prob_enf_nd         <- Prob_enforcement
                                    if(!exists("Prob_enf_demarcated")) Prob_enf_demarcated <- Prob_enforcement
                                    
                                    if(!exists("T_enf_private"))       T_enf_private       <- T_enforcement
                                    if(!exists("T_enf_nd"))            T_enf_nd            <- T_enforcement
                                    if(!exists("T_enf_demarcated"))    T_enf_demarcated    <- T_enforcement
                                    
                                    prob_enf <- switch(as.character(type),
                                                       "1" = Prob_enf_private,
                                                       "2" = Prob_enf_nd,
                                                       "3" = Prob_enf_demarcated,
                                                       Prob_enforcement)
                                    
                                    fine_sh  <- switch(as.character(type),
                                                       "1" = fine_share_private,
                                                       "2" = fine_share_nd,
                                                       "3" = fine_share_demarcated,
                                                       0)
                                    
                                    T_win    <- switch(as.character(type),
                                                       "1" = T_enf_private,
                                                       "2" = T_enf_nd,
                                                       "3" = T_enf_demarcated,
                                                       0)
                                    
                                } else {
                                    # homogeneous case
                                    if(!exists("Prob_enforcement")) Prob_enforcement <- 0
                                    if(!exists("T_enforcement"))    T_enforcement    <- 0
                                    if(!exists("fine_share"))       fine_share       <- 0
                                    
                                    prob_enf <- Prob_enforcement
                                    fine_sh  <- fine_share
                                    T_win    <- T_enforcement
                                }
                                
                                if(is.na(prob_enf) || !is.finite(prob_enf)) prob_enf <- 0
                                if(is.na(fine_sh)  || !is.finite(fine_sh))  fine_sh  <- 0
                                if(is.na(T_win)    || !is.finite(T_win))    T_win    <- 0
                                
                                # clamp
                                if(prob_enf < 0) prob_enf <- 0
                                if(prob_enf > 1) prob_enf <- 1
                                if(T_win < 0)    T_win <- 0
                                
                                # probability of at least one inspection within window
                                p_catch <- 0
                                if(T_win > 0){
                                    p_catch <- 1 - (1 - prob_enf)^T_win
                                }
                                if(is.na(p_catch) || !is.finite(p_catch)) p_catch <- 0
                                
                                gain_cell <- (1 - p_catch) * gain_cell
                                expected_fine <- p_catch * fine_sh * max(firm_pi, 0)
                                if(is.na(expected_fine) || !is.finite(expected_fine)) expected_fine <- 0
                            }
                            
                            # Moratorium market loss proxy (only if flag_moratorium == 1) - based on mean expected profit
                            moratorium_market <- 0
                            if(exists("flag_moratorium") && isTRUE(flag_moratorium == 1)){
                                moratorium_market <- moratorium_loss_horizon * moratorium_penalty * max(firm_pi, 0)
                                if(is.na(moratorium_market) || !is.finite(moratorium_market)) moratorium_market <- 0
                            }
                            
                            # Decision rule
                            if((!exists("flag_enforcement") || isTRUE(flag_enforcement == 0)) &&
                               (!exists("flag_moratorium")  || isTRUE(flag_moratorium  == 0))){
                                if(gain_cell <= cost_clear) next
                            } else {
                                if(gain_cell <= (cost_clear + expected_fine + moratorium_market)) next
                            }
                            
                            # ---------------------------------------------------------
                            # Execute deforestation (keep original pipeline/updates)
                            # ---------------------------------------------------------
                            
                            forest_gone[t,p] <<- forest_gone[t,p] + 1
                            forest_gone_firms[t,p] <<- forest_gone_firms[t,p] + 1   # <-- novo
                            
                            
                            print(paste("Cutting trees at time", t))
                            print(paste("Deforester", deforester, "cut forest"))
                            print(forests_coord[o,])
                            
                            world[for_i,for_k,t,p] <<- deforester
                            
                            # Register moratorium punishment window for this firm
                            if(flag_moratorium==1){
                                ban_until[deforester,p] <<- max(ban_until[deforester,p], t + moratorium_length)
                            }
                            
                            if(exists("last_deforest")){
                                last_deforest[for_i,for_k,p] <<- t
                            }
                            
                            reborn[for_i,for_k,t,p]  <<- 2
                            def_property              <<- which(world[,,t,p]==deforester, arr.ind = TRUE)
                            
                            theta[for_i,for_k,t,p]   <<- theta[def_id[1,"row"],def_id[1,"col"],t,p] * (1 + forest_theta_gain)
                            
                            # herdar estado da célula "def_id"
                            L[for_i,for_k,t,p]       <<- L[def_id[1,"row"],def_id[1,"col"],t,p]
                            RDint[for_i,for_k,t,p]   <<- RDint[def_id[1,"row"],def_id[1,"col"],t,p]
                            sales[for_i,for_k,t,p]   <<- sales[def_id[1,"row"],def_id[1,"col"],t,p]
                            revenues[for_i,for_k,t,p]<<- revenues[def_id[1,"row"],def_id[1,"col"],t,p]
                            agri[for_i,for_k,t,p]    <<- agri[def_id[1,"row"],def_id[1,"col"],t,p]
                            unshocked_price_land[for_i,for_k,t,p] <<- unshocked_price_land[def_id[1,"row"],def_id[1,"col"],t,p]
                            cost[for_i,for_k,t,p]    <<- cost[def_id[1,"row"],def_id[1,"col"],t,p]
                            
                            # capital: copia simples só para evitar NA (inputs_f vai redefinir depois)
                            K[for_i,for_k,t,p] <<- K[def_id[1,"row"],def_id[1,"col"],t,p]
                            if(is.na(K[for_i,for_k,t,p])) K[for_i,for_k,t,p] <<- 0
                            
                            # Use cost_clear (baseline uses price_deforestation)
                            wealth[for_i,for_k,t,p] <<- (p_wealth[deforester,t,p] - cost_clear)/(nrow(def_property)+1)
                            def_exp                 <<- wealth[for_i,for_k,t,p] + cost_clear
                            
                            for(h in 1:nrow(def_property)){
                                wealth_share_prop <- wealth[,,t,p][def_property[h,"row"],def_property[h,"col"]] / p_wealth[deforester,t,p]
                                wealth[,,t,p][def_property[h,"row"],def_property[h,"col"]] <<- wealth[,,t,p][def_property[h,"row"],def_property[h,"col"]] - def_exp*wealth_share_prop
                            }
                            
                            p_wealth[deforester,t,p] <<- p_wealth[deforester,t,p] - cost_clear
                        }
                    }
                }
            }
        }
    }
}
