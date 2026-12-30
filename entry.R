#### Market for cells or rebound to the mean in case of default
entry_f <- function(){
    
    if(existing_producers[z,t,p] == 1){
        
        w <- p_wealth[z,t,p]
        s <- mkt_share[z,t,p]
        if(is.na(w) || !is.finite(w)) w <- 0
        if(is.na(s) || !is.finite(s)) s <- 0
        
        if(w < 0 | s < 0.001){
            
            bankrupt_counter[p]         <<- bankrupt_counter[p] + 1
            bankrupt[t,p]               <<- bankrupt[t,p] + 1
            p_bankrupt[z,t,p]           <<- 1
            
            cells_on_sale               <<- which(world[,,t,p] == z, arr.ind = TRUE)
            mkt_share_cell_on_sale[,]   <<- 0
            cells_on_sale_meta[,]       <<- 0
            if(nrow(cells_on_sale) > 0){
                
                den_out <- p_output[z,t,p]
                if(is.na(den_out) || !is.finite(den_out) || den_out <= 0) den_out <- 1
                
                for(l in 1:nrow(cells_on_sale)){
                    oi <- cells_on_sale[l,"row"]
                    ok <- cells_on_sale[l,"col"]
                    
                    out_cell <- output[oi,ok,t,p]
                    if(is.na(out_cell) || !is.finite(out_cell) || out_cell < 0) out_cell <- 0
                    
                    ms_cell <- mkt_share[z,t,p] * out_cell / den_out
                    if(is.na(ms_cell) || !is.finite(ms_cell) || ms_cell < 0) ms_cell <- 0
                    
                    mkt_share_cell_on_sale[l,"ms"] <<- ms_cell
                    cells_on_sale_meta[l,"origin"]    <<- 1
                    cells_on_sale_meta[l,"seller_id"] <<- z
                    cells_on_sale_meta[l,"ms"]        <<- ms_cell
                    cells_on_sale_meta[l,"sold"]      <<- 0
                }
                
                for(j in 1:nrow(cells_on_sale)){
                    if(flag_auction == 1){
                        auction_f(j)
                    }else{
                        mean_entry_f(j)
                    }
                }
            }
            
            if(flag_auction == 1 & flag_land_abandon == 1){
                
                mkt_share[z,t,p]            <<- 0
                existing_producers[z,t,p]   <<- 0
                
                if(flag_auction == 1){
                    unsold_ms <- sum(cells_on_sale_meta[cells_on_sale_meta[,"sold"]==0,"ms"], na.rm = TRUE)
                    if(is.na(unsold_ms) || !is.finite(unsold_ms) || unsold_ms < 0) unsold_ms <- 0
                    
                    if(unsold_ms != 0){
                        n_active <- sum(existing_producers[,t,p] == 1, na.rm = TRUE)
                        if(is.na(n_active) || n_active <= 0) n_active <- 1
                        
                        for(zzz in 1:dim(existing_producers)[1]){
                            if(existing_producers[zzz,t,p] == 1 && zzz != z){
                                mkt_share[zzz,t,p] <<- mkt_share[zzz,t,p] + (unsold_ms / n_active)
                            }
                        }
                    }
                }
                
            }else{
                
                if(flag_auction == 1){
                    unsold_ms <- sum(cells_on_sale_meta[cells_on_sale_meta[,"sold"]==0,"ms"], na.rm = TRUE)
                    if(is.na(unsold_ms) || !is.finite(unsold_ms) || unsold_ms < 0) unsold_ms <- 0
                    
                    if(unsold_ms == 0){
                        mkt_share[z,t,p] <<- 0
                    }else{
                        temp_old_mkt_shares <<- unsold_ms
                        
                        sh_vec <- mkt_share[,t,p]
                        sh_vec[!is.finite(sh_vec) | is.na(sh_vec)] <- 0
                        sh_vec[z] <- NA
                        sh_vec <- sh_vec[!is.na(sh_vec) & sh_vec > 0]
                        
                        if(length(sh_vec) > 0){
                            temp_new_mkt_shares <<- mean(sh_vec)
                        }else{
                            temp_new_mkt_shares <<- 0
                        }
                        
                        n_active <- sum(existing_producers[,t,p] == 1, na.rm = TRUE)
                        if(is.na(n_active) || n_active <= 1) n_active <- 2
                        
                        for(zzz in 1:dim(existing_producers)[1]){
                            if(existing_producers[zzz,t,p] == 1 && zzz != z){
                                mkt_share[zzz,t,p] <<- mkt_share[zzz,t,p] + (temp_old_mkt_shares / (n_active - 1))
                                mkt_share[zzz,t,p] <<- mkt_share[zzz,t,p] - (temp_new_mkt_shares / (n_active - 1))
                            }
                        }
                        
                        mkt_share[z,t,p] <<- temp_new_mkt_shares
                    }
                    
                }else{
                    temp_old_mkt_shares <<- sum(cells_on_sale_meta[cells_on_sale_meta[,"sold"]==0,"ms"], na.rm = TRUE)
                    if(is.na(temp_old_mkt_shares) || !is.finite(temp_old_mkt_shares) || temp_old_mkt_shares < 0) temp_old_mkt_shares <- 0
                    
                    sh_vec <- mkt_share[,t,p]
                    sh_vec[!is.finite(sh_vec) | is.na(sh_vec)] <- 0
                    sh_vec[z] <- NA
                    sh_vec <- sh_vec[!is.na(sh_vec) & sh_vec > 0]
                    
                    if(length(sh_vec) > 0){
                        temp_new_mkt_shares <<- mean(sh_vec)
                    }else{
                        temp_new_mkt_shares <- 0
                    }
                    
                    n_active <- sum(existing_producers[,t,p] == 1, na.rm = TRUE)
                    if(is.na(n_active) || n_active <= 1) n_active <- 2
                    
                    for(zzz in 1:dim(existing_producers)[1]){
                        if(existing_producers[zzz,t,p] == 1 && zzz != z){
                            mkt_share[zzz,t,p] <<- mkt_share[zzz,t,p] + (temp_old_mkt_shares / (n_active - 1))
                            mkt_share[zzz,t,p] <<- mkt_share[zzz,t,p] - (temp_new_mkt_shares / (n_active - 1))
                        }
                    }
                    mkt_share[z,t,p] <<- temp_new_mkt_shares
                }
                
                sh_now <- mkt_share[,t,p]
                sh_now[!is.finite(sh_now) | is.na(sh_now)] <- 0
                
                if(sum(sh_now < 0) > 0){
                    red_neg <- sum(sh_now[sh_now < 0])
                    pos_id  <- which(sh_now > 0)
                    if(length(pos_id) > 0){
                        sh_now[pos_id] <- sh_now[pos_id] + red_neg/length(pos_id)
                    }
                    sh_now[sh_now < 0] <- 0
                }
                
                mkt_share[,t,p] <<- sh_now
                
                if(nrow(cells_on_sale) > 0){
                    local_cell_reb <- which(cells_on_sale_meta[1:nrow(cells_on_sale),"sold"] == 0)
                    if(length(local_cell_reb) > 0){
                        coords <- cells_on_sale[local_cell_reb,,drop=FALSE]
                        p_wealth[z,t,p] <<- sum(wealth[,,t,p][coords], na.rm = TRUE)
                    }else{
                        p_wealth[z,t,p] <<- 0
                    }
                }else{
                    p_wealth[z,t,p] <<- 0
                }
            }
            
            sh <- mkt_share[,t,p]
            sh[!is.finite(sh) | is.na(sh)] <- 0
            sh[sh < 0] <- 0
            ssum <- sum(sh)
            
            if(is.finite(ssum) && ssum > 0){
                mkt_share[,t,p] <<- sh / ssum
            }else{
                active <- which(existing_producers[,t,p] == 1)
                sh <- rep(0, length(sh))
                if(length(active) > 0) sh[active] <- 1/length(active)
                mkt_share[,t,p] <<- sh
            }
            
            if(!isTRUE(all.equal(sum(mkt_share[,t,p]), 1))){
                print(paste("AUCTION ERROR at time ", t, ": Market shares do not sum up to 1", sep = ""))
            }
        }
    }
}

auction_landgrab_pool_f <- function(){
    if(flag_land_grabbing != 1) return(invisible(NULL))
    if(flag_auction != 1) return(invisible(NULL))
    
    active_lg <- which(cells_on_sale_LG[, "active", p] == 1)
    if(length(active_lg) == 0) return(invisible(NULL))
    
    cells_on_sale <<- array(0, dim = c(length(active_lg), 2))
    colnames(cells_on_sale) <<- c("row","col")
    cells_on_sale_meta[,] <<- 0
    
    for(jj in 1:length(active_lg)){
        idx <- active_lg[jj]
        cells_on_sale[jj, "row"] <<- cells_on_sale_LG[idx, "row", p]
        cells_on_sale[jj, "col"] <<- cells_on_sale_LG[idx, "col", p]
        cells_on_sale_meta[jj, "origin"]    <<- 2
        cells_on_sale_meta[jj, "seller_id"] <<- NA
        cells_on_sale_meta[jj, "ms"]        <<- 0
        cells_on_sale_meta[jj, "sold"]      <<- 0
    }
    
    for(j in 1:nrow(cells_on_sale)){
        auction_f(j)
    }
    
    invisible(NULL)
}