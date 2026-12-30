# LAND GRABBING

land_grabbing_f <- function(){
    if(flag_land_grabbing != 1) return(invisible(NULL))
    
    eligible_cells <- which(world[,,t,p] == 0 & land_type[,,p] == 2 & grabbed_land[,,t,p] == 0 & lg_embargo[,,t,p] == 0, arr.ind = TRUE)
    if(is.null(nrow(eligible_cells)) || nrow(eligible_cells) == 0) return(invisible(NULL))
    
    for(cc in 1:nrow(eligible_cells)){
        i <- eligible_cells[cc, "row"]
        k <- eligible_cells[cc, "col"]
        
        if(!has_adjacent_farm(i,k)) next
        target_now <- rbinom(1, 1, P_target_LG)
        if(target_now == 0) next
        
        hat_P_land <- expected_land_price_LG(i,k)
        q_success  <- (1 - P_enf_LG)^T_grilagem
        gain_exp   <- hat_P_land * q_success
        
        if(gain_exp > C_grilagem){
            grabbed_land[i,k,t,p] <<- 1
            grab_age[i,k,t,p]     <<- 1
            world[i,k,t,p]        <<- 0
            agri[i,k,t,p]         <<- 0
            output[i,k,t,p]       <<- 0
            pot_output[i,k,t,p]   <<- 0
            sales[i,k,t,p]        <<- 0
            revenues[i,k,t,p]     <<- 0
            profit[i,k,t,p]       <<- 0
            wealth[i,k,t,p]       <<- 0
            L[i,k,t,p]            <<- 0
            K[i,k,t,p]            <<- 0
            K_avail[i,k,t,p]      <<- 0
            K_desired[i,k,t,p]    <<- 0
            I_order[i,k,t,p]      <<- 0
            forest_gone[t,p] <<- forest_gone[t,p] + 1
            forest_gone_lg[t,p] <<- forest_gone_lg[t,p] + 1   # <-- novo
            print(paste("Cutting trees at time", t))
            print(paste("Land grabber cut forest"))
        }
    }
    
    invisible(NULL)
}