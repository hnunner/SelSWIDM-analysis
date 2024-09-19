# CONSTANTS ----
MERGE_ROOT_DIR        <- "./data/split"
SS_DATA_COMPLETE_PATH <- "./data/simulation-summary-complete.csv"
SS_DATA_FILTERED_PATH <- "./data/simulation-summary-filtered.csv"
RS_DATA_COMPLETE_PATH <- "./data/round-summary-complete.csv"
RS_DATA_FILTERED_PATH <- "./data/round-summary-filtered.csv"


# LOCAL HELPER FUNCTIONS ----

# Recursively reads and merges all CSVs
# filename        - the filename of the CSVs to read
# merge_root_dir  - the root directory to read the CSVs from
read_and_merge_csvs <- function(filename, merge_root_dir = MERGE_ROOT_DIR) {
  merged <- NULL
  dirs <- list.dirs(merge_root_dir, recursive = FALSE)
  for (d in dirs) {
    csvFilepath <- paste(d, "/data/nunnerbuskens/", filename, sep = "")
    csvContent <- read.csv(csvFilepath, sep = ";")
    
    # add nb.N from config.properties
    cfgFilepath <- paste(d, "/config.properties", sep = "")
    configFile <- readLines(cfgFilepath)
    nbNLine <- grep("nb.N=", configFile, value = TRUE)
    if (length(nbNLine) > 0) {
      nbN <- as.numeric(strsplit(nbNLine, "=")[[1]][2])
      csvContent$nb.N <- nbN
    } 
    
    if (is.null(merged)) {
      merged <- csvContent
    } else {
      merged <- rbind(merged, csvContent)
    }
  }
  return(merged)
}

# Merges simulation summary data, if no such data already exists
merge_ss_data <- function(ss_data_path, filter) {
  
  # read
  merged <- read_and_merge_csvs(gsub("-(complete|filtered)", "", basename(ss_data_path)))
  
  # extend
  merged <- merged %>% 
    mutate(sim.cnt = 1:nrow(merged)) %>% 
    mutate(
      sim.uid = paste("1#", merged$sim.cnt, "#1", sep = ""),
      nb.selective   = factor(if_else(nb.selective == "true", "selective", "random")), 
      nb.isselective = if_else(nb.selective == "selective", 1, 0)
    )
  
  # filter 
  if (filter) {
    merged <- merged %>% 
      filter(
        net.pathlength.pre.epidemic.av < 100
      )
  } 
  
  # write
  write.csv2(merged, ss_data_path)
  
  # return
  return(merged)
}

# Merges round summary data, if no such data already exists
merge_rs_data <- function(rs_data_path, filter) {
  
  # read
  merged <- read_and_merge_csvs(gsub("-(complete|filtered)", "", basename(rs_data_path)))
  
  # extend
  merged <- merged %>% 
    mutate(sim.cnt = cumsum(sim.round == 1)) %>% 
    mutate(
      sim.uid = paste("1#", merged$sim.cnt, "#1", sep = ""),
      nb.selective = factor(if_else(nb.selective == "true", "selective", "random")), 
      nb.isselective = if_else(nb.selective == "selective", 1, 0)
    )
  
  # filter
  if (filter) {
    merged <- merged %>% 
      filter(sim.cnt %in% unique(read_ss_data_filtered()$sim.cnt))
  }
  
  # write
  write.csv2(merged, rs_data_path)
  
  # return
  return(merged)
}

# Reads the simulation summary data
# ss_data_path  - path to the simulation summary CSV file to be imported
# filter        - flag indicating whether to filter out negligible data, consisting of
#                   1. disconnected networks
read_ss_data <- function(ss_data_path, filter) {
  
  # read
  if (!file.exists(ss_data_path)) {
    message(ss_data_path, " not yet merged. Starting to merge ...")
    ss_data <- merge_ss_data(ss_data_path, filter)
    message("Merge complete.")
  } else {
    message("Starting to read already merged ", ss_data_path, " ...")
    ss_data <- read.csv(ss_data_path, sep = ";")
    message("Read complete.")
  }
  
  # return
  return(ss_data)
}

# Reads the round summary data for 
# rs_data_path  - path to the round summary CSV file to be imported
# filter        - flag indicating whether to filter out negligible data, consisting of
#                   1. disconnected networks -- realized via simulation IDs (sim.cnt) taken from filtered simulation summary data
read_rs_data <- function(rs_data_path, filter) {
  
  # read
  if (!file.exists(rs_data_path)) {
    message(rs_data_path, " not yet merged. Starting to merge ...")
    rs_data <- merge_rs_data(rs_data_path, filter)
    message("Merge complete.")
  } else {
    message("Starting to read already merged ", rs_data_path, " ...")
    rs_data <- read.csv(rs_data_path, sep = ";")
    message("Read complete.")
  }
  
  # return  
  return(rs_data)
}



# TARGETS ----

# Reads complete simulation summary data
read_ss_data_complete <- function() {
  return(read_ss_data(SS_DATA_COMPLETE_PATH, filter = FALSE))
}

# Reads filtered simulation summary data
read_ss_data_filtered <- function() {
  return(read_ss_data(SS_DATA_FILTERED_PATH, filter = TRUE))
}

# Reads complete round summary data
read_rs_data_complete <- function() {
  return(read_rs_data(RS_DATA_COMPLETE_PATH, filter = FALSE))
}

# Reads filtered round summary data
read_rs_data_filtered <- function() {
  return(read_rs_data(RS_DATA_FILTERED_PATH, filter = TRUE))
}
