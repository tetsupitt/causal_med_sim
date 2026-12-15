
# Perhaps we could save all the coefficients (alpha, beta etc.) into a RData file. 
#	We can also save a design matrix with all the x’s into an RData file  
#	Read those two into the script with the data generation function and incorporate them 


generate_dat <- function(actual_dat = design_matrix, # data with all the x's
                         n,                          # number of participants
                         m_type,                     # type of mediator - binary or continuous
                         y_type,                     # type of outcome - binary or continuous
                         scenario.                   # the functional form deviation
                         ){ 
  
  dat <- actual_dat[sample(nrow(actual_dat), n), ] 
  
  # Error terms
  e_i_mediator <- rnorm(n, 0, 0.6) # Error term for the mediator model
  e_i_outcome <- rnorm(n, 0, 0.6) # Error term for the outcome model
  
  
  if(scenario == "A"){
    
    if(mtype == "binary"){
      
      logit_M <- alpha_0 + TM_effect * dat$trt +
        alpha_1 * dat$x_a + alpha_2 * dat$x_b + alpha_3 * dat$x_c + alpha_4 * dat$x_d +
        alpha_5 * dat$x_e + alpha_6 * dat$x_f + alpha_7 * dat$x_g + alpha_8 * dat$x_h +
        alpha_9 * dat$x_i + alpha_10 * dat$x_j + alpha_11 * dat$x_k + alpha_12 * dat$x_l
      
      # the following instead of repeating for each scenario we can take it out and add it in the bottom?
      dat$M <- rbinom(n, 1, plogis(logit_M))
      
      
    } else if(mtype == "continuous"){
      
      
    }
    
    if(ytype == "binary"){
      
    } else if(ytype == "continuous"){
      
      
    }
    
  } else if(scenario == "B"){
    
    
    if(mtype == "binary"){
      
    } else if(mtype == "continuous"){
      
      
    }
    
    if(ytype == "binary"){
      
    } else if(ytype == "continuous"){
      
      
    }
    
    
    
  } else if(scenario == "C"){
    
    if(mtype == "binary"){
      
    } else if(mtype == "continuous"){
      
      
    }
    
    if(ytype == "binary"){
      
    } else if(ytype == "continuous"){
      
      
    }
    
    
    
  } else if(scenario == "D") {
    
    if(mtype == "binary"){
      
    } else if(mtype == "continuous"){
      
      
    }
    
    if(ytype == "binary"){
      
    } else if(ytype == "continuous"){
      
      
    }
    
    
  }
  
  
  

  
  
}