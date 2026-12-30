# PUBLIC LABORATORY (R&D financed by government tax revenues)
#
# Output of this module:
#   - gain_public[t,p]: public innovation gain freely available to all firms at period t
#   - public_budget[t,p]: phi * government revenue from taxes collected in (t-1)
#   - RD_public[t,p]: public_budget[t,p] * rd_effort
#   - innovators_public[t,p]: count of successful public innovations

# Helper: compute government revenue in a given period (tt) and MC replication (pp)
get_gov_revenue <- function(tt, pp){
    if(tt < 1){
        return(0)
    }

    # Flag meanings in this codebase:
    # 1) tax on conventional proportional to revenues (collected in profit_f -> sum_tax)
    # 2) tax on conventional proportional to profits  (collected in profit_f -> sum_tax)
    # 3) tax on conventional R&D (implemented in rd_f via tax[,,tt,pp])
    # 5) proportional cut on revenues (implemented in profit_f, but not stored as sum_tax)

    if(flag_conv_tax %in% c(1,2)){
        return(sum_tax[tt,pp])
    }

    if(flag_conv_tax == 3){
        return(sum(tax[,,tt,pp], na.rm = TRUE))
    }

    # For other flags, we treat government revenue as zero (no stored tax receipts).
    return(0)
}

public_lab_f <- function(){
    # Default: off / no revenue / no innovation
    gain_public[t,p]       <<- 0
    public_budget[t,p]     <<- 0
    RD_public[t,p]         <<- 0
    innovators_public[t,p] <<- 0

    if(flag_public_lab != 1){
        return(invisible(NULL))
    }

    # Require taxation to be on and past transient
    if(flag_conv_tax == 0){
        return(invisible(NULL))
    }

    if(t <= ergodic_trans){
        return(invisible(NULL))
    }

    # Use previous period's government revenue to fund current public R&D
    gov_rev_prev <- get_gov_revenue(t-1, p)
    if(!is.finite(gov_rev_prev) || gov_rev_prev <= 0){
        return(invisible(NULL))
    }

    public_budget[t,p] <<- phi * gov_rev_prev
    RD_public[t,p]     <<- public_budget[t,p] * rd_effort         # Receita do laboratorio publico = phi*Gov_Rev_t-1

    # Same innovation logic as in rd.R, replacing firm revenues with government revenues.
    # With a single public lab, scaling uses its own RD level
    max_RD_prev <- suppressWarnings(max(RDint[,,t-1,p], na.rm = TRUE))
    if(!is.finite(max_RD_prev) || max_RD_prev <= 0){
        gain_public[t,p] <<- 0
        return(invisible(NULL))
    }
    
    RD_scaling_public <- min(RD_public[t,p]/max_RD_prev,1)
    innovate_public   <- exp(-iota * RD_scaling_public)

    if(rbernoulli(1, 1 - innovate_public) == TRUE){
        innovators_public[t,p] <<- innovators_public[t,p] + 1
        gain_public[t,p]       <<- (rbeta(1,2,2) * (abs(theta_max) + abs(theta_min))) + theta_min
    } else {
        gain_public[t,p]       <<- 0
    }

    invisible(NULL)
}
