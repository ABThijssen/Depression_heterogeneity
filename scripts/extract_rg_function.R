extract_rg_function <- function(log_files) {



# Create an empty dataframe to save rg results in
rg_data_extracted <- tibble(
  p1 = character(),
  p2 = character(),
  rg = numeric(),
  rg_se = numeric(),
  rg_z = numeric(),
  p = numeric(),
  h2_p1 = numeric(),
  h2_p1_se = numeric(),
  h2_p1_z = numeric(),
  h2_p2 = numeric(),
  h2_p2_se = numeric(),
  h2_p2_z = numeric(),
  gcov = numeric(),
  gcov_se = numeric(),
  gcov_z = numeric())

# Loop over all the log files
for (log_file in log_files) {
  
  # Initialize variables
  extract_summary <- character(0)
  extract_covariance_line <- character(0)
  extract_heritability_line <- character(0)
  found_summary <- FALSE
  found_covariance_line <- FALSE
  found_heritability_line <- FALSE
  
  con <- file(log_file, "r")
  while (TRUE) {
    line <- readLines(con, n = 1)
    if (length(line) == 0) {
      break  # End of file
    }
    
    if (found_heritability_line) {
      extract_heritability_line <- c(extract_heritability_line, line)
    }
    
    if (grepl("Heritability of phenotype 1", line)) {
      found_heritability_line <- TRUE
    }
    
    if (found_covariance_line) {
      extract_covariance_line <- c(extract_covariance_line, line)
    }
    
    if (grepl("Genetic Covariance", line)) {
      found_covariance_line <- TRUE
    }
    
    if (found_summary) {
      extract_summary <- c(extract_summary, line)
    }
    
    if (grepl("Summary of Genetic Correlation Results", line)) {
      found_summary <- TRUE
    }
  }
  close(con)
  
  # Extract heritability values
  heritability_line <- extract_heritability_line[2] %>% strsplit(": ") %>% unlist()
  heritability_string <- heritability_line[2] %>% strsplit(" ") %>% unlist()
  heritability <- heritability_string[1] %>% as.numeric()
  heritability_se <- heritability_string[2] %>% unlist() %>% gsub("[())]", "",.) %>% as.numeric()
  heritability_z <- heritability/heritability_se
  
  # Extract covariance values
  covariance_line <- extract_covariance_line[2] %>% strsplit(": ") %>% unlist()
  covariance_string <- covariance_line[2] %>% strsplit(" ") %>% unlist()
  covariance <- covariance_string[1] %>% as.numeric()
  covariance_se <- covariance_string[2] %>% unlist() %>% gsub("[())]", "",.) %>% as.numeric()
  covariance_z <- covariance/covariance_se
  
  # Extract rg values and put them in a df
  extract_summary <- head(extract_summary, 2)
  split_summary <- lapply(extract_summary, function(line) unlist(strsplit(line, "\\s+")))
  df <- as.data.frame(do.call(rbind, split_summary))
  
  # Clean up df
  df <- df %>%
    set_names(unlist(df[1, ])) %>%
    slice(-1) 
  df <- df %>%
    rename(rg_se = se,
           rg_z = z,
           h2_p2 = h2_obs,
           h2_p2_se = h2_obs_se) %>%
    mutate(across(c(rg,rg_se,rg_z,p,h2_p2,h2_p2_se,h2_int,h2_int_se,gcov_int,gcov_int_se),as.numeric)) %>%
    mutate(h2_p1 = heritability,
           h2_p1_se = heritability_se,
           h2_p1_z = heritability_z,
           h2_p2_z = h2_p2/h2_p2_se,
           gcov = covariance,
           gcov_se = covariance_se,
           gcov_z = covariance_z) %>%
    mutate(p1 = sub(".sumstats.gz", "", basename(p1), fixed = TRUE),
           p2 = sub(".sumstats.gz", "", basename(p2), fixed = TRUE)) %>%
    mutate(z_diff = rg_z - gcov_z) %>%
    mutate(h2_p1_z = round(h2_p1_z, 2),
           z_diff = round(z_diff, 2),
           p1 = sub("\\.LDSC$","",p1),
           p2 = sub("\\.LDSC$","",p2),
           p1 = sub("GWAS.","",p1),
           p2 = sub("GWAS.","",p2),
           z_check = if_else(h2_p1_z < 3.5, 0, 1)) %>%
    select(p1,p2,rg,rg_se,rg_z,p,h2_p1,h2_p1_se,h2_p1_z,h2_p2,h2_p2_se,h2_p2_z,gcov,gcov_se,gcov_z,z_diff,z_check)
  
  
  # Combine current dataframe with the rest
  rg_data_extracted <- bind_rows(rg_data_extracted,df)
}

return(rg_data_extracted)

}
