# ENVIRONMENTAL ENFORCEMENT (command-and-control)
#
# Logic:
# - Only cells that are forests in the initial condition (t=1) are eligible for inspections.
# - Each eligible cell is independently inspected each period with probability Prob_enforcement.
# - If inspected and the cell was deforested in the last T_enforcement periods,
#   the current owner pays a fine equal to fine * p_wealth[z,t,p].
# - After paying, the owner loses the cell: it becomes a "wasteland" (world==9999)
#   and cannot be used until it turns back into forest via the existing regeneration
#   rule in preliminary_f (time_to_forest).
#
# Notes:
# - Fine revenue is destroyed (does not enter govt budget).
# - We update producer wealth p_wealth and (optionally) distribute the fine across
#   cell-level wealth stocks proportionally, to keep stock consistency.

enforcement_f <- function(){
    if(!exists("flag_enforcement") || isTRUE(flag_enforcement == 0)){
        return(invisible(NULL))
    }
    
    if(!exists("Prob_enforcement") || !exists("T_enforcement") || !exists("fine_share")){
        stop("Enforcement is ON but Prob_enforcement / T_enforcement / fine are not defined.")
    }
    
    if(!exists("flag_land_types")) flag_land_types <- 0
    
    eligible <- which(forest0_mask[,,p], arr.ind = TRUE)
    if(nrow(eligible) == 0) return(invisible(NULL))
    
    inspected_now <- 0
    detected_now  <- 0
    seized_now    <- 0
    fines_now     <- 0
    
    for(o in 1:nrow(eligible)){
        ii <- eligible[o,"row"]
        kk <- eligible[o,"col"]
        
        type <- 1L
        if(isTRUE(flag_land_types == 1) && exists("land_type")){
            type_tmp <- land_type[ii,kk,p]
            if(!is.na(type_tmp)) type <- type_tmp
        }
        
        if(isTRUE(flag_land_types == 1)){
            if(!exists("Prob_enf_private"))    Prob_enf_private    <- Prob_enforcement
            if(!exists("Prob_enf_nd"))         Prob_enf_nd         <- Prob_enforcement
            if(!exists("Prob_enf_demarcated")) Prob_enf_demarcated <- Prob_enforcement
            
            if(!exists("T_enf_private"))       T_enf_private       <- T_enforcement
            if(!exists("T_enf_nd"))            T_enf_nd            <- T_enforcement
            if(!exists("T_enf_demarcated"))    T_enf_demarcated    <- T_enforcement
            
            Prob_cell <- if(type==1L) Prob_enf_private else if(type==2L) Prob_enf_nd else Prob_enf_demarcated
            T_win     <- if(type==1L) T_enf_private    else if(type==2L) T_enf_nd    else T_enf_demarcated
        } else {
            Prob_cell <- Prob_enforcement
            T_win     <- T_enforcement
        }
        
        if(runif(1) < Prob_cell){
            inspected_now <- inspected_now + 1
            
            if(world[ii,kk,t,p] == 0 || world[ii,kk,t,p] == 9999) next
            
            t_def <- last_deforest[ii,kk,p]
            if(is.na(t_def)) next
            if((t - t_def) > T_win) next
            
            detected_now <- detected_now + 1
            owner <- world[ii,kk,t,p]
            
            if(is.na(owner) || owner <= 0 || owner > dim(p_wealth)[1]) next
            
            fine_amount <- 0
            
            if(isTRUE(flag_enforcement == 1)){
                if(isTRUE(flag_land_types == 1)){
                    if(!exists("fine_share_private"))    fine_share_private    <- 0
                    if(!exists("fine_share_nd"))         fine_share_nd         <- 0
                    if(!exists("fine_share_demarcated")) fine_share_demarcated <- 0
                    fine_sh <- if(type==1L) fine_share_private else if(type==2L) fine_share_nd else fine_share_demarcated
                } else {
                    if(!exists("fine_share")) fine_share <- 0
                    fine_sh <- fine_share
                }
                
                firm_pi <- if(exists("p_profit")) p_profit[owner, t-1, p] else NA
                if(is.na(firm_pi) || is.infinite(firm_pi)){
                    firm_cells <- which(world[,,t-1,p] == owner, arr.ind = TRUE)
                    firm_pi <- if(nrow(firm_cells)>0) sum(profit[,,t-1,p][firm_cells], na.rm = TRUE) else 0
                }
                if(is.na(firm_pi) || is.infinite(firm_pi)) firm_pi <- 0
                
                fine_amount <- fine_sh * max(firm_pi, 0)
            }
            
            if(isTRUE(flag_enforcement == 2)){
                owner_wealth <- p_wealth[owner,t,p]
                fine_amount  <- fine * owner_wealth
            }
            
            if(is.na(fine_amount) || !is.finite(fine_amount) || fine_amount <= 0) fine_amount <- 0
            
            owner_wealth <- p_wealth[owner,t,p]
            p_wealth[owner,t,p] <<- max(owner_wealth - fine_amount, 0)
            fines_now <- fines_now + fine_amount
            
            prop_cells <- which(world[,,t,p] == owner, arr.ind = TRUE)
            if(nrow(prop_cells) > 0){
                w_vec <- wealth[,,t,p][prop_cells]
                w_sum <- sum(w_vec, na.rm = TRUE)
                if(is.finite(w_sum) && w_sum > 0 && fine_amount > 0){
                    for(h in 1:nrow(prop_cells)){
                        rr <- prop_cells[h,"row"]; cc <- prop_cells[h,"col"]
                        share <- wealth[rr,cc,t,p] / w_sum
                        wealth[rr,cc,t,p] <<- max(wealth[rr,cc,t,p] - fine_amount * share, 0)
                    }
                }
            }
            
            world[ii,kk,t,p] <<- 9999
            agri[ii,kk,t,p]  <<- 0
            
            L[ii,kk,t,p]          <<- 0
            K[ii,kk,t,p]          <<- 0
            RDint[ii,kk,t,p]      <<- 0
            IMint[ii,kk,t,p]      <<- 0
            sales[ii,kk,t,p]      <<- 0
            revenues[ii,kk,t,p]   <<- 0
            tot_cost[ii,kk,t,p]   <<- 0
            profit[ii,kk,t,p]     <<- 0
            
            seized_now <- seized_now + 1
            
            new_prop <- which(world[,,t,p] == owner, arr.ind = TRUE)
            if(nrow(new_prop) == 0){
                existing_producers[owner,t,p] <<- 0
                n_property[owner,t,p]         <<- 0
            } else {
                existing_producers[owner,t,p] <<- 1
                n_property[owner,t,p]         <<- nrow(new_prop)
            }
        }
    }
    
    enf_inspected[t,p]  <<- enf_inspected[t,p]  + inspected_now
    enf_detected[t,p]   <<- enf_detected[t,p]   + detected_now
    enf_seized[t,p]     <<- enf_seized[t,p]     + seized_now
    enf_fines_paid[t,p] <<- enf_fines_paid[t,p] + fines_now
    
    invisible(NULL)
}

land_grabbing_enforcement_f <- function(){
    if(flag_land_grabbing != 1) return(invisible(NULL))
    
    g_cells <- which(grabbed_land[,,t,p] == 1, arr.ind = TRUE)
    if(is.null(nrow(g_cells)) || nrow(g_cells) == 0) return(invisible(NULL))
    
    for(gg in 1:nrow(g_cells)){
        ii <- g_cells[gg, "row"]
        kk <- g_cells[gg, "col"]
        
        detected <- rbinom(1, 1, P_enf_LG)
        
        if(detected == 1){
            grabbed_land[ii,kk,t,p] <<- 0
            grab_age[ii,kk,t,p]     <<- 0
            lg_embargo[ii,kk,t,p]   <<- 1
            lg_embargo_age[ii,kk,t,p] <<- 0
            world[ii,kk,t,p]        <<- 9999
            agri[ii,kk,t,p]         <<- 0
        } else {
            grab_age[ii,kk,t,p] <<- grab_age[ii,kk,t,p] + 1
            if(grab_age[ii,kk,t,p] >= T_grilagem){
                grabbed_land[ii,kk,t,p] <<- 0
                grab_age[ii,kk,t,p]     <<- 0
                add_cell_on_sale_LG(ii,kk)
            }
        }
    }
    
    invisible(NULL)
}