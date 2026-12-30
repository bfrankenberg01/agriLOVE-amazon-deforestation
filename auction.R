auction_f <- function(j){
    origin_now <- if(exists("cells_on_sale_meta")) cells_on_sale_meta[j, "origin"] else 1
    seller_now <- if(exists("cells_on_sale_meta")) cells_on_sale_meta[j, "seller_id"] else z
    
    zz <<- 1
    for (zz in 1:dim(existing_producers)[1]) {
        property    <<- which(world[,,t-1,p]==zz, arr.ind = T)
        value_sale  <<- min_land_price
        seller_ok   <- TRUE
        if(!is.na(seller_now) && seller_now > 0){
            seller_ok <- (seller_now != zz)
        }
        if(existing_producers[zz,t,p]==1 & seller_ok & ((wealth_share_bid*p_wealth[zz,t,p]) > value_sale) ){
            close_cell      <<- ray_closest_cell(property,cells_on_sale[j,"row"],cells_on_sale[j,"col"])
            ray_sep         <<- ray_separation(close_cell["row"],close_cell["col"],cells_on_sale[j,"row"],cells_on_sale[j,"col"])
            if(t-ud_mean_time>0){
                if(mean(p_unfilled_demand[zz,t:(t-ud_mean_time),p])<=0){
                    auction_ud <<-0 
                }else{
                    auction_ud <<-1
                }
            }else{
                auction_ud  <<-0 
            }
            
            ber_mean        <<- auction_ud*exp(-rho*ray_sep)
            if(ber_mean<0){print(paste("WARNING: Producer",zz,"with negative probability of bidding"))}
            p_bidding[zz]   <<- rbernoulli(1, ber_mean)
        }else{
            p_bidding[zz]   <<- FALSE
        }
    }
    bidders         <<- which(p_bidding==TRUE)
    bids            <<- wealth_share_bid*p_wealth[,t,p][bidders]
    ordered_bids    <<- order(bids, decreasing =TRUE)
    if(length(bidders)>0){ 
        print("sold in auction")
        prop_agri       <<- which(world[,,t,p]==bidders[ordered_bids[1]], arr.ind = T)[1,]
        agri[cells_on_sale[j,"row"],cells_on_sale[j,"col"],t,p]   <<- agri[,,t,p][prop_agri["row"],prop_agri["col"]]
        if(length(bidders)==1){
            bid_exp         <<- bids[ordered_bids[1]]
        }else{
            bid_exp         <<- bids[ordered_bids[2]]
        }
        auction_paid_n[p] <<- auction_paid_n[p] + 1
        auction_paid_price[auction_paid_n[p], "row", p]        <<- cells_on_sale[j,"row"]
        auction_paid_price[auction_paid_n[p], "col", p]        <<- cells_on_sale[j,"col"]
        auction_paid_price[auction_paid_n[p], "time", p]       <<- t
        auction_paid_price[auction_paid_n[p], "price_paid", p] <<- bid_exp
        prop            <<- which(world[,,t-1,p]==bidders[ordered_bids[1]], arr.ind = T)
        wealth[cells_on_sale[j,"row"],cells_on_sale[j,"col"],t,p] <<- (p_wealth[,t,p][bidders[ordered_bids[1]]] - bid_exp)/(nrow(prop)+1)
        acq_exp         <<- wealth[cells_on_sale[j,"row"],cells_on_sale[j,"col"],t,p] + bid_exp
        h <<- 1
        for(h in 1:nrow(prop)){
            wealth_share_prop                           <<- wealth[,,t,p][prop[h,"row"],prop[h,"col"]]/p_wealth[,t,p][bidders[ordered_bids[1]]]
            wealth[,,t,p][prop[h,"row"],prop[h,"col"]]  <<- wealth[,,t,p][prop[h,"row"],prop[h,"col"]] - acq_exp*wealth_share_prop
        }
        p_wealth[,t,p][bidders[ordered_bids[1]]]                    <<- p_wealth[,t,p][bidders[ordered_bids[1]]] - acq_exp
        world[cells_on_sale[j,"row"],cells_on_sale[j,"col"],t,p]    <<- bidders[ordered_bids[1]]
        mkt_share[bidders[ordered_bids[1]],t,p]                     <<- mkt_share[bidders[ordered_bids[1]],t,p] + cells_on_sale_meta[j, "ms"]
        cells_on_sale_meta[ j, "sold"]                            <<- 1 
        sales_counter[p]                                            <<- sales_counter[p] +1
        reborn[cells_on_sale[j,"row"],cells_on_sale[j,"col"],t,p]   <<- 2
        if(origin_now == 2){
            idx_lg <- which(cells_on_sale_LG[, "active", p] == 1 &
                                cells_on_sale_LG[, "row", p] == cells_on_sale[j,"row"] &
                                cells_on_sale_LG[, "col", p] == cells_on_sale[j,"col"])
            if(length(idx_lg) > 0){
                cells_on_sale_LG[idx_lg[1], "active", p]           <<- 0
                cells_on_sale_LG[idx_lg[1], "sold_this_period", p] <<- 1
            }
        }
    }else{
        if(origin_now == 2){
            # keep LG land on sale forever; do nothing
        }else if(flag_land_abandon==1){
            abandon_counter[p]                                          <<- abandon_counter[p] + 1
            print(paste("abandoned in auction", t, "producer", z ))
            world[cells_on_sale[j,"row"],cells_on_sale[j,"col"],t,p]    <<- 9999
            agri[cells_on_sale[j,"row"],cells_on_sale[j,"col"],t,p]     <<- 0
        }else{
            abandon_counter[p]                                          <<- abandon_counter[p] + 1
            mean_entry_f(j)
        }
    }
}