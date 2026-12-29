#================================ Clean data ================================

#' [Test code]
# input = tar_read(raw_data)

cleanup_data = function(input){

  new_cols = c("worms", "location", "yr")
  
  output = separate(input, site, into = new_cols, sep = "_",
                remove = FALSE, convert = TRUE) %>% 
    mutate(
      date = as.Date(date),
      year = format(date, "%Y"),
      hours = seconds/3600,
      index = factor((paste(date, site, test_number, sep = "_")))
    ) %>% 
    select(-test_name) %>% 
    
    # Drop height <=2cm
    filter(height_cm >= 2)
  
  # output1 = output %>%
  #   filter(year == 2024) %>% 
  #   mutate(diff = initial_moisture_pc - final_moisture_pc)
  # 
  # hist(output1$initial_moisture_pc)
  
  return(output)
}

#================================ Split data ================================

#' [Test code]
# data = tar_read(clean_data)

split_data = function(data){
  
  # Read in data
  data2 <- data %>% 
    # Create a unique ID for each infiltration measurement
    mutate(
      index = factor((paste(date, site, test_number, sep = "_")))
    ) %>% 
    as.data.frame()
  
  # Pull unique indexes
  indexs = unique(data2$index)

  # Set output directory
  out_dir <- "_split-measurements"
  
  # Split data into unique dataframes for each index
  for(i in indexs){
    datai = data2 %>% 
      filter(index == i)
    
    # Pull file name from index column
    name = as.character(unique(datai$index))
    
    write.csv(datai,
              file.path(out_dir, paste0(name, ".csv")),
              row.names = FALSE)
    
  }
  
  # List files that were just split
  split_list = list.files(out_dir, full.names = TRUE)
  
  return(split_list)
  
}


#================================ Compute K_sat ================================

#' [Test code]
# path = "_split-measurements/2024-05-25_EW_E_24_3.csv"

compute_Ksat = function(path){
  
  # Read in data
  df = read.csv(path)
  
  # Define variables from data
  # Fixed parameters
  r = 5 # Radius of infiltrometer
  L = 5 # Depth infiltrometer is inserted into ground
  beta = 1.23 # a parameter that Philip says “takes account of the hydraulic inefficiency of the flow paths,” (default β = 1.23)
  eta = 0.43 # Soil porosity, assumed??
  
  # Parameters pulled from data
  H_0 = max(df$height_cm) # Initial water depth
  moist_initial = unique(df$initial_moisture_pc / 100) # Initial moisture content (unitless proportion)
  moist_final = unique(df$final_moisture_pc / 100) # Final moisture content (unitless proportion)
  
  # Computed parameters
  delta_moist = moist_final - moist_initial
  d_theta = delta_moist * eta # Change in porosity
  
  
  #' [WIP]
  # We can likely put an if statement here, to ensure we only fit a polynomail
  # to datasets with enough points. Something like:
  
  # ifelse(min(df$height_cm) - max(df$height_cm) > 5, continue, stop)
  
  # In case of fail, we may fit some kind of polynomial and extrapolate out to get a
  # "minumum detectable value"
  
  # We may also look at the R2 of the polynomial fit. If the R2 is poor, may not
  # be applicable to use our method. May also have it drop the last mm.
  
  
  # Fit a second order polynomial to the water drop rate
  fit <- lm(data = df,
            height_cm ~ hours +I(hours^2)
  )
  df$predic = predict(fit) # Generate predictions for plotting 
  R_squared = summary(fit)$r.squared # Pull R2
  
  # Pull the coefficients from the fit
  a2 = tidy(fit)[[3, "estimate"]]
  a1 = tidy(fit)[[2, "estimate"]]
  a0 = tidy(fit)[[1, "estimate"]]
  
  
  # Define a function to compute d_R
  # R being the distance from the source of the sphere to the wetting front
  d_R_fn <- function(R_initial) {
    R_calc <- r * sqrt((H_0 - (H_0 / 2)) / (d_theta * ((2 * R_initial / 3) + L)))
    d_R = abs(R_initial - R_calc)
    return(d_R)
  }
  
  # Run an optimizer to solve for R_final
  opt <- optim(par = 23, # Initial value, something reasonable
               fn = d_R_fn,
               method = "Brent", # Method
               lower = 1e-6, # Lower bound, small value prevents negative solutions
               upper = 100, # Upper bound, just in case
  )
  R_final <- opt$par
  
  # opt$convergence # Check convergence, should be 0
  
  # Compute f(R)
  f_R = log(( r /(2 * R_final))*((R_final + L)/((r / 2)+ L)))
  
  # Compute Ksat (cm/hr)
  K_sat = -(2 * a2 / a1)*(L - ((beta *(r^2)*f_R)/(2 * L)))
  
  # Compute C (cm) wetting front capillary suction head, a negative value
  C = (a1 / K_sat)*((L -((beta * (r^2) * f_R)/(2 * L)))) + a0 + L
  
  
  # Grab file name
  file_name = tools::file_path_sans_ext(basename(path))
  
  
  # Export file name, data with predictions, Ksat, and C in a list
  list_out = list(file_name = file_name, data = df, K_sat = K_sat,
                  C = C, R_squared = R_squared)
  
  return(list_out)
  
}


#================================ Plotting ================================

#' [Test code]
# input = tar_read(Ksat_list_18cccad9d41adcce)

plotting = function(input){
  
  # Plot
  plot = ggplot(data = input[[2]]) +
    geom_point(mapping = aes(x = hours, y = height_cm)) +
    geom_line(mapping = aes(x = hours, y = predic)) +
    scale_y_continuous(limits = c(0, 40)) +
    labs(
      title = input[[1]],
      x = "Time (hrs)",
      y = "Height (cm)",
      subtitle = paste0("K_sat: ", round(input[[3]], 2),
                        "cm/hr | C: ", round(input[[4]], 2),
                        "cm | R^2: ", round(input[[5]], 4))
    )
  
  out_path = paste0("_plot-outputs/", input[[1]], ".png")
  ggsave(out_path, plot, width = 4, height = 4)
  
  return(out_path)
  
}


#================================ Ksat pre-proroccessing ================================

#' [Test code]
# input = tar_read(all_Ksats)

prepro_ksat = function(input){
  new_cols = c("date", "worms", "site", "yr", "test_location")
  
  output = separate(input, file_name, into = new_cols, sep = "_",
                    remove = FALSE, convert = TRUE) %>% 
    mutate(
      date = as.Date(date),
      year = format(date, "%Y")
      ) %>% 
    select(-file_name)
  
  return(output)
  
}

#================================ Ksat stats ================================

#' [Test code]
# input = tar_read(clean_Ksats)

stats_ksat = function(input){
  
  input %>% 
    group_by(year, worms) %>% 
    summarize(mean = mean(K_sat), sd = sd(K_sat))
  
  
  # Pull unique years of measurement for comparisons
  years = unique(input$year)
  
  # Perform lm on each year
  for(i in years){
    # Grab year i's data
    inputi = input %>% 
      filter(year == i)
    
    # Fit lm (lm slope is the same as t-test)
    model = lm(data = inputi, K_sat ~ worms)
  
    print(check_model(model, check = c("linearity", "homogeneity", "qq", "normality")))
    
    coefs = tidy(model) %>% 
      mutate(year = i)
    
    # Pull results together
    ifelse(i == first(years),
           output <- coefs,
           output <- merge(output, coefs, all = TRUE))
    
  }
  
  output2 = output %>%
    group_by(year) %>% 
    mutate(
      mean = if_else(term == "(Intercept)",
                     estimate,
                     estimate + estimate[term == "(Intercept)"]),
      mean_se = if_else(
        term == "(Intercept)",
        std.error,
        sqrt(std.error^2 - std.error[term == "(Intercept)"]^2))
    ) %>% 
    ungroup()
  
  # Save
  out_path = "_data-outputs/ksat_stats.csv"
  write.csv(output2, out_path, row.names = FALSE)
  
  return(out_path)
  
}


#================================ All plots ================================

#' [Test code]
# input = tar_read(clean_data)

plot_all = function(input){
  
  # Plot
  plot = ggplot(data = input, aes(y = height_cm, x = hours, group = index)) +
    geom_line() +
    geom_point() +
    facet_wrap(vars(year, worms), ncol = 2) +
    
    scale_x_continuous(
      name = "Time (hrs)",
      trans = scales::pseudo_log_trans(sigma = 0.25, base = 10),
      breaks = c(0, 1, 2, 4, 6, 8),
      expand = expansion(mult = c(0.15, 0.05))
    ) +
    
    
    theme(legend.position = "bottom",
          panel.grid.major.x = element_line(color = "white"),
          panel.grid.major.y = element_blank(),
          panel.grid.minor = element_blank(),
          panel.background = element_blank(),
          text = element_text(family = "sans"),
          panel.border = element_rect(color = "black", fill = NA, linewidth = 0.5),
          
          legend.key.width = unit(1.5, "cm"),
          legend.key = element_blank(),
          
          strip.background = element_rect(
            fill = "white",   # or any color
            color = "white",  # border color
            linewidth = 0.5
          ),
          strip.placement = "outside",
          strip.text = element_text(
            family = "sans",
            size = 12,
            color = "black",
            hjust = 0,   # left
            vjust = 0  # vertical centering
            
          )
    )
  
  out_path = "_plot-outputs/all_plot.png"
  ggsave(out_path, plot, width = 12, height = 14)
  
  return(out_path)
}



#================================ Testing ================================
# 
# datat = read_csv("_split-measurements/2024-07-01_EW_E_24_15.csv") %>% 
#   mutate(
#     dh = c(0, diff(height_cm)),
#     ddh = c(0, diff(dh))
#          )
# 
# 
# datat = read_csv("_split-measurements/2025-10-06_EW_G_25_3.csv") %>% 
#   mutate(
#     dh = c(0, diff(height_cm)),
#     ddh = c(0, diff(dh))
#   )
# 
# # Fit BP
# bp <- breakpoints(height_cm ~ seconds + I(seconds^2), data = datat, h = 4, breaks = 1)
# summary(bp)
# datai$seconds[bp$breakpoints]  
# 
# datat$predic = fitted(bp, breaks = 1)
# 
# # Fit a second order polynomial to the water drop rate
# fit <- lm(data = df,
#           height_cm ~ hours +I(hours^2)
# )
# df$predic = predict(fit) # Generate predictions for plotting 
# R_squared = summary(fit)$r.squared # Pull R2
# 
# 
# ggplot(data = datat) +
#   geom_point(mapping = aes(x = seconds, y = height_cm)) +
#   geom_line(mapping = aes(x = seconds, y = predic))
# 
# 
# ggplot(data = datat) +
#   geom_point(mapping = aes(x = seconds, y = dh))
# 
# 
# ggplot(data = datat) +
#   geom_point(mapping = aes(x = seconds, y = ddh))
# 
# 







