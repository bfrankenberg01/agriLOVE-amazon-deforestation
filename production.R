# production.R
# Aggregate cell-level outputs/costs to producer level
# Assumes production_farm_f() has already filled: pot_output[,,t,p], output[,,t,p], cost[,,t,p]

production_f <- function(){
    
    # loop over producers
    for(z in 1:dim(existing_producers)[1]){
        
        # Determine existence by land ownership (robust to missing/incorrect existing_producers flags)
        property <- which(world[,,t,p] == z, arr.ind = TRUE)
        
        if(nrow(property) == 0){
            existing_producers[z,t,p] <<- 0
            p_pot_output[z,t,p] <<- 0
            p_output[z,t,p]     <<- 0
            p_cost[z,t,p]       <<- Inf
            next
        }else{
            existing_producers[z,t,p] <<- 1
        }
        
        # totals
        pot_tot <- sum(pot_output[,,t,p][property], na.rm = TRUE)
        out_tot <- sum(output[,,t,p][property],     na.rm = TRUE)
        
        if(!is.finite(pot_tot) || is.na(pot_tot)) pot_tot <- 0
        if(!is.finite(out_tot) || is.na(out_tot)) out_tot <- 0
        
        p_pot_output[z,t,p] <<- pot_tot
        p_output[z,t,p]     <<- out_tot
        
        # unit cost: weighted mean by realized output (avoid NaN when weights sum to 0)
        wts <- output[,,t,p][property]
        if(is.na(out_tot) || out_tot <= 0 || sum(wts, na.rm = TRUE) <= 0){
            p_cost[z,t,p] <<- Inf
        }else{
            uc <- suppressWarnings(weighted.mean(cost[,,t,p][property], wts, na.rm = TRUE))
            if(!is.finite(uc) || is.na(uc)) uc <- Inf
            p_cost[z,t,p] <<- uc
        }
    }
}
