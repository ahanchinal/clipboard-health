# Install and load required packages: lubridate, openxlsx, and reshape2 for data manipulation and export.
if (!require(lubridate)) {
  install.packages("lubridate")
  library(lubridate)
}
if (!require(openxlsx)) {
  install.packages("openxlsx")
  library(openxlsx)
}

# Assuming the 'clipboard' data frame is already loaded in the R environment.

# Convert relevant columns to date-time objects
clipboard$SHIFT_CREATED_AT <- ymd_hms(clipboard$SHIFT_CREATED_AT)
clipboard$SHIFT_START_AT <- ymd_hms(clipboard$SHIFT_START_AT)
clipboard$OFFER_VIEWED_AT <- ymd_hms(clipboard$OFFER_VIEWED_AT)
clipboard$CLAIMED_AT <- ymd_hms(clipboard$CLAIMED_AT)
clipboard$CANCELED_AT <- ymd_hms(clipboard$CANCELED_AT)
clipboard$DELETED_AT <- ymd_hms(clipboard$DELETED_AT)

# Define the columns to be analyzed
time_columns <- c("SHIFT_CREATED_AT", "SHIFT_START_AT", "OFFER_VIEWED_AT", "CLAIMED_AT", "CANCELED_AT", "DELETED_AT")

# Helper function to format difftime into "X days Y hours Z mins"
format_difftime_dhm <- function(diff_time) {
  if (is.na(diff_time)) {
    return(NA_character_)
  }
  
  # Convert to minutes and handle negative values
  total_mins <- as.numeric(abs(diff_time), units = "mins")
  sign <- ifelse(diff_time < 0, "-", "")
  
  days <- floor(total_mins / (60 * 24))
  hours <- floor((total_mins %% (60 * 24)) / 60)
  minutes <- floor(total_mins %% 60)
  
  result <- paste0(sign, days, "d ", hours, "h ", minutes, "m")
  return(result)
}

# Create a list to store all the formatted matrices
all_matrices <- list()

# Define a function to perform the analysis for a given subset of data
analyze_shifts_for_excel <- function(data_subset, title) {
  cat(paste("--- Analysis for", title, "---\n"))
  
  # Create an empty CHARACTER matrix to store the formatted results.
  time_diff_matrix <- matrix(NA_character_, nrow = length(time_columns), ncol = length(time_columns))
  rownames(time_diff_matrix) <- time_columns
  colnames(time_diff_matrix) <- time_columns
  
  # Loop through all pairs of time columns
  for (i in 1:length(time_columns)) {
    for (j in 1:length(time_columns)) {
      if (i != j) {
        col1 <- time_columns[i]
        col2 <- time_columns[j]
        
        # Calculate time difference and find the mean, handling missing data
        valid_data <- na.omit(data_subset[, c(col1, col2)])
        if (nrow(valid_data) > 0) {
          # Calculate the mean difftime object
          avg_diff <- mean(valid_data[[col2]] - valid_data[[col1]])
          
          # Use the new helper function to format the output
          formatted_diff <- format_difftime_dhm(avg_diff)
          time_diff_matrix[i, j] <- formatted_diff
        }
      }
    }
  }
  
  # Print the formatted matrix to the console
  print(time_diff_matrix, quote = FALSE)
  cat("\n")
  
  # Return the formatted matrix as a data frame
  return(as.data.frame(time_diff_matrix))
}


# 1. For those shifts that are deleted
deleted_shifts <- clipboard[!is.na(clipboard$DELETED_AT), ]
all_matrices[["Deleted Shifts"]] <- analyze_shifts_for_excel(deleted_shifts, "Shifts that are Deleted")

# 2. For those shifts that are viewed
viewed_shifts <- clipboard[!is.na(clipboard$OFFER_VIEWED_AT), ]
all_matrices[["Viewed Shifts"]] <- analyze_shifts_for_excel(viewed_shifts, "Shifts that are Viewed")

# 3. For those shifts that are claimed
claimed_shifts <- clipboard[!is.na(clipboard$CLAIMED_AT), ]
all_matrices[["Claimed Shifts"]] <- analyze_shifts_for_excel(claimed_shifts, "Shifts that are Claimed")

# 4. For those shifts that are cancelled
cancelled_shifts <- clipboard[!is.na(clipboard$CANCELED_AT), ]
all_matrices[["Cancelled Shifts"]] <- analyze_shifts_for_excel(cancelled_shifts, "Shifts that are Cancelled")

# 5. For those shifts that are started
started_shifts <- clipboard[!is.na(clipboard$SHIFT_START_AT), ]
all_matrices[["Started Shifts"]] <- analyze_shifts_for_excel(started_shifts, "Shifts that are Started")

# Export all matrices to a single Excel file with a sheet for each matrix
excel_filename <- "Average_Shift_Time_Differences.xlsx"
write.xlsx(all_matrices, file = excel_filename)
cat(paste("All analysis results saved to a single Excel file:", excel_filename, "\n"))













# This script calculates the number of shifts canceled before and after other key events.

# Install and load required packages
if (!require(lubridate)) {
  install.packages("lubridate")
  library(lubridate)
}
if (!require(openxlsx)) {
  install.packages("openxlsx")
  library(openxlsx)
}

# Assuming the 'clipboard' data frame is already loaded in the R environment.
# Note: You should have a data frame named 'clipboard' available in your R session.
# For example, if you read it from a CSV:
# clipboard <- read.csv("your_data_file.csv")

# Convert relevant columns to date-time objects
clipboard$SHIFT_CREATED_AT <- ymd_hms(clipboard$SHIFT_CREATED_AT)
clipboard$SHIFT_START_AT <- ymd_hms(clipboard$SHIFT_START_AT)
clipboard$OFFER_VIEWED_AT <- ymd_hms(clipboard$OFFER_VIEWED_AT)
clipboard$CLAIMED_AT <- ymd_hms(clipboard$CLAIMED_AT)
clipboard$CANCELED_AT <- ymd_hms(clipboard$CANCELED_AT)
clipboard$DELETED_AT <- ymd_hms(clipboard$DELETED_AT)

# Filter for shifts that have a CANCELED_AT timestamp
cancelled_shifts <- clipboard[!is.na(clipboard$CANCELED_AT), ]

# Define a function to count shifts canceled before and after a specific event
count_canceled_shifts <- function(data_subset, event_column, event_name) {
  # Count shifts where CANCELED_AT is before the specified event
  before_count <- sum(data_subset$CANCELED_AT < data_subset[[event_column]], na.rm = TRUE)
  
  # Count shifts where CANCELED_AT is after the specified event
  after_count <- sum(data_subset$CANCELED_AT > data_subset[[event_column]], na.rm = TRUE)
  
  return(data.frame(Event = event_name, Before = before_count, After = after_count))
}

# Run the count function for each event and combine the results
cancelled_counts_created <- count_canceled_shifts(cancelled_shifts, "SHIFT_CREATED_AT", "Created")
cancelled_counts_started <- count_canceled_shifts(cancelled_shifts, "SHIFT_START_AT", "Started")
cancelled_counts_viewed <- count_canceled_shifts(cancelled_shifts, "OFFER_VIEWED_AT", "Viewed")
cancelled_counts_claimed <- count_canceled_shifts(cancelled_shifts, "CLAIMED_AT", "Claimed")

# Combine all the count data frames into a single one
all_counts <- rbind(cancelled_counts_created, cancelled_counts_started, cancelled_counts_viewed, cancelled_counts_claimed)

# Print the final table to the console
print("Count of Shifts Canceled Before and After Other Events:")
print(all_counts)

# Export the results to a new Excel file
excel_filename <- "Cancelled_Shifts_Counts.xlsx"
write.xlsx(all_counts, file = excel_filename, sheetName = "Cancelled_Counts")
cat(paste("\nResults saved to a new Excel file:", excel_filename, "\n"))













# This script analyzes claimed shifts, grouping by worker and time slot.
# It requires the 'dplyr' and 'lubridate' packages for data manipulation.

# Install and load required packages
if (!require(lubridate)) {
  install.packages("lubridate")
  library(lubridate)
}
if (!require(dplyr)) {
  install.packages("dplyr")
  library(dplyr)
}

# Assuming the 'clipboard' data frame is already loaded in the R environment.
# Note: This code now correctly uses the 'WORKER_ID' column name.

# Convert relevant columns to date-time objects for proper calculation
clipboard$SHIFT_CREATED_AT <- ymd_hms(clipboard$SHIFT_CREATED_AT)
clipboard$SHIFT_START_AT <- ymd_hms(clipboard$SHIFT_START_AT)
clipboard$CLAIMED_AT <- ymd_hms(clipboard$CLAIMED_AT)

# Analyze and summarize the claimed shifts data
claimed_shifts_summary <- clipboard %>%
  # Filter for only the shifts that have been claimed
  filter(!is.na(CLAIMED_AT)) %>%
  
  # Calculate the duration of the shift in hours
  mutate(
    duration_hours = as.numeric(SHIFT_START_AT - SHIFT_CREATED_AT, units = "hours"),
    # Extract the hour from the claimed time to use as a "slot"
    claimed_hour = hour(CLAIMED_AT)
  ) %>%
  
  # Group the data by worker and the hour the shift was claimed
  group_by(WORKER_ID, claimed_hour) %>%
  
  # Summarize the data to get the count and average duration for each group
  summarise(
    shifts_claimed_count = n(),
    average_duration_hours = mean(duration_hours, na.rm = TRUE)
  ) %>%
  
  # Sort the results in descending order by the hour the job was claimed
  arrange(desc(claimed_hour)) %>%
  
  # Ungroup the data to finalize the table
  ungroup()

# Print the final summary table to the console
print("Summary of Claimed Shifts by Worker and Claimed Hour:")
print(claimed_shifts_summary)











# This script provides a detailed summary of UNIQUE shift data for a specific workplace
# and exports the results to a CSV file.
# It requires the 'dplyr' and 'lubridate' packages for data manipulation and analysis.

# Install and load required packages
if (!require(lubridate)) {
  install.packages("lubridate")
  library(lubridate)
}
if (!require(dplyr)) {
  install.packages("dplyr")
  library(dplyr)
}

# Assuming the 'clipboard' data frame is already loaded in the R environment.
# Note: This code assumes your data frame includes 'WORKPLACE_ID' and 'SHIFT_ID'.
# A placeholder 'pay' column is created for this example to make the script runnable.
clipboard <- clipboard %>%
  mutate(pay = runif(n(), min = 15, max = 30))

# Convert relevant columns to date-time objects
clipboard$SHIFT_CREATED_AT <- ymd_hms(clipboard$SHIFT_CREATED_AT)
clipboard$SHIFT_START_AT <- ymd_hms(clipboard$SHIFT_START_AT)
clipboard$OFFER_VIEWED_AT <- ymd_hms(clipboard$OFFER_VIEWED_AT)
clipboard$CLAIMED_AT <- ymd_hms(clipboard$CLAIMED_AT)
clipboard$CANCELED_AT <- ymd_hms(clipboard$CANCELED_AT)
clipboard$DELETED_AT <- ymd_hms(clipboard$DELETED_AT)

# Define the workplace ID to analyze
target_workplace_id <- "5e5e85ea43a2390016e3d65c"

# Filter the data for the specific workplace
workplace_data <- clipboard %>%
  filter(WORKPLACE_ID == target_workplace_id)

# Create a data frame of distinct shifts based on SHIFT_ID for specific calculations
unique_shifts_data <- workplace_data %>%
  distinct(SHIFT_ID, .keep_all = TRUE)

# Create a data frame to store the summary results
summary_df <- data.frame(
  Metric = character(),
  Value = numeric(),
  stringsAsFactors = FALSE
)

# Function to add a metric to the summary data frame
add_metric <- function(metric_name, value) {
  return(data.frame(Metric = metric_name, Value = value, stringsAsFactors = FALSE))
}

# 1. Total distinct shifts
total_distinct_shifts <- nrow(unique_shifts_data)
summary_df <- rbind(summary_df, add_metric("Total distinct shifts created", total_distinct_shifts))

# 2. Distinct shifts in AM, PM, and Noc slots
unique_shifts_data <- unique_shifts_data %>%
  mutate(created_hour = hour(SHIFT_CREATED_AT))

am_shifts <- sum(unique_shifts_data$created_hour >= 0 & unique_shifts_data$created_hour < 12, na.rm = TRUE)
pm_shifts <- sum(unique_shifts_data$created_hour >= 12 & unique_shifts_data$created_hour < 20, na.rm = TRUE)
noc_shifts <- sum(unique_shifts_data$created_hour >= 20 & unique_shifts_data$created_hour <= 23, na.rm = TRUE)

summary_df <- rbind(summary_df, add_metric("Distinct shifts in AM (00:00-11:59)", am_shifts))
summary_df <- rbind(summary_df, add_metric("Distinct shifts in PM (12:00-19:59)", pm_shifts))
summary_df <- rbind(summary_df, add_metric("Distinct shifts in Noc (20:00-23:59)", noc_shifts))

# 3. Number of shifts that were claimed
claimed_shifts_count <- sum(!is.na(workplace_data$CLAIMED_AT))
summary_df <- rbind(summary_df, add_metric("Number of shifts claimed", claimed_shifts_count))

# 4. Number of distinct shifts that were deleted
deleted_shifts_count <- sum(!is.na(unique_shifts_data$DELETED_AT))
summary_df <- rbind(summary_df, add_metric("Number of distinct shifts deleted", deleted_shifts_count))

# 5. Number of shifts that were deleted after claimed
deleted_after_claimed <- workplace_data %>%
  filter(!is.na(DELETED_AT) & !is.na(CLAIMED_AT) & DELETED_AT > CLAIMED_AT) %>%
  nrow()
summary_df <- rbind(summary_df, add_metric("Shifts deleted after claimed", deleted_after_claimed))

# 6. Number of shifts that were cancelled
cancelled_shifts_count <- sum(!is.na(workplace_data$CANCELED_AT))
summary_df <- rbind(summary_df, add_metric("Number of shifts cancelled", cancelled_shifts_count))

# 7. Number of shifts that were cancelled after being claimed
cancelled_after_claimed <- workplace_data %>%
  filter(!is.na(CANCELED_AT) & !is.na(CLAIMED_AT) & CANCELED_AT > CLAIMED_AT) %>%
  nrow()
summary_df <- rbind(summary_df, add_metric("Shifts cancelled after being claimed", cancelled_after_claimed))

# 8. Number of distinct shifts that were deleted after being viewed
deleted_after_viewed_distinct_count <- unique_shifts_data %>%
  filter(!is.na(DELETED_AT) & !is.na(OFFER_VIEWED_AT) & DELETED_AT > OFFER_VIEWED_AT) %>%
  nrow()
summary_df <- rbind(summary_df, add_metric("Distinct shifts deleted after being viewed", deleted_after_viewed_distinct_count))

# 9. Total views per distinct shift
total_views_count <- sum(!is.na(workplace_data$OFFER_VIEWED_AT))
avg_views_per_shift <- total_views_count / total_distinct_shifts
summary_df <- rbind(summary_df, add_metric("Total views per distinct shift", round(avg_views_per_shift, 2)))

# 10. Average duration of distinct shifts
avg_duration_hours <- mean(as.numeric(unique_shifts_data$SHIFT_START_AT - unique_shifts_data$SHIFT_CREATED_AT, units = "hours"), na.rm = TRUE)
summary_df <- rbind(summary_df, add_metric("Average duration of distinct shifts (hours)", round(avg_duration_hours, 2)))

# 11. Average pay of distinct shifts
avg_pay <- mean(unique_shifts_data$pay, na.rm = TRUE)
summary_df <- rbind(summary_df, add_metric("Average pay of distinct shifts", round(avg_pay, 2)))

# 12. Average hour of day that distinct shifts were created at
avg_created_hour <- mean(hour(unique_shifts_data$SHIFT_CREATED_AT), na.rm = TRUE)
summary_df <- rbind(summary_df, add_metric("Average hour of day distinct shifts were created", round(avg_created_hour, 2)))

# 13. Average hour of day that shifts were claimed at
avg_claimed_hour <- mean(hour(workplace_data$CLAIMED_AT), na.rm = TRUE)
summary_df <- rbind(summary_df, add_metric("Average hour of day shifts were claimed", round(avg_claimed_hour, 2)))

# 14. Average hour of day that distinct shifts started at
avg_started_hour <- mean(hour(unique_shifts_data$SHIFT_START_AT), na.rm = TRUE)
summary_df <- rbind(summary_df, add_metric("Average hour of day distinct shifts started", round(avg_started_hour, 2)))

# Export the final data frame to a CSV file
write.csv(summary_df, "workplace_summary.csv", row.names = FALSE)
cat(paste("\nAnalysis complete. Results have been saved to 'workplace_summary.csv'.\n"))













# This script generates and displays graphs for the claimed and viewed times of shifts
# for the entire dataset. It requires the 'dplyr', 'lubridate', and 'ggplot2' packages.

# Install and load required packages
if (!require(lubridate)) {
  install.packages("lubridate")
  library(lubridate)
}
if (!require(dplyr)) {
  install.packages("dplyr")
  library(dplyr)
}
if (!require(ggplot2)) {
  install.packages("ggplot2")
  library(ggplot2)
}

# Assuming the 'clipboard' data frame is already loaded in the R environment.
# Note: This code assumes your data frame includes the relevant date-time columns.
clipboard <- clipboard

# Convert relevant columns to date-time objects
clipboard$SHIFT_CREATED_AT <- ymd_hms(clipboard$SHIFT_CREATED_AT)
clipboard$OFFER_VIEWED_AT <- ymd_hms(clipboard$OFFER_VIEWED_AT)
clipboard$CLAIMED_AT <- ymd_hms(clipboard$CLAIMED_AT)

# --- Graph Generation Section ---
# Create a histogram for the frequency of shifts claimed by hour of the day.
# We filter out NA values to only plot shifts that were actually claimed.
claimed_shifts_plot <- ggplot(clipboard %>% filter(!is.na(CLAIMED_AT)), aes(x = hour(CLAIMED_AT))) +
  geom_histogram(binwidth = 1, fill = "#1F78B4", color = "white") +
  labs(title = "Frequency of Shifts Claimed by Hour of Day (All Workplaces)",
       x = "Hour of Day (0-23)",
       y = "Number of Shifts Claimed") +
  theme_minimal() +
  scale_x_continuous(breaks = 0:23)

# Print the claimed shifts plot to the R console output
print(claimed_shifts_plot)

# Create a histogram for the frequency of shifts viewed by hour of the day.
# We filter out NA values to only plot shifts that were actually viewed.
viewed_shifts_plot <- ggplot(clipboard %>% filter(!is.na(OFFER_VIEWED_AT)), aes(x = hour(OFFER_VIEWED_AT))) +
  geom_histogram(binwidth = 1, fill = "#33A02C", color = "white") +
  labs(title = "Frequency of Shifts Viewed by Hour of Day (All Workplaces)",
       x = "Hour of Day (0-23)",
       y = "Number of Shifts Viewed") +
  theme_minimal() +
  scale_x_continuous(breaks = 0:23)

# Print the viewed shifts plot to the R console output
print(viewed_shifts_plot)









# This script processes an entire dataset to generate a summary of key shift metrics
# for each unique workplace. The final summary is exported to a CSV file.
# It requires the 'dplyr' and 'lubridate' packages for data manipulation.

# Install and load required packages
if (!require(lubridate)) {
  install.packages("lubridate")
  library(lubridate)
}
if (!require(dplyr)) {
  install.packages("dplyr")
  library(dplyr)
}

# Assuming the 'clipboard' data frame is already loaded in the R environment.
# Note: This code assumes your data frame includes 'WORKPLACE_ID', 'SHIFT_ID', and relevant date-time columns.
# A placeholder 'pay' column is created for this example to make the script runnable.
clipboard <- clipboard %>%
  mutate(pay = runif(n(), min = 15, max = 30))

# Convert relevant columns to date-time objects
clipboard$SHIFT_CREATED_AT <- ymd_hms(clipboard$SHIFT_CREATED_AT)
clipboard$SHIFT_START_AT <- ymd_hms(clipboard$SHIFT_START_AT)
clipboard$OFFER_VIEWED_AT <- ymd_hms(clipboard$OFFER_VIEWED_AT)
clipboard$CLAIMED_AT <- ymd_hms(clipboard$CLAIMED_AT)

# Get a list of all unique workplace IDs
all_workplace_ids <- unique(clipboard$WORKPLACE_ID)

# Create an empty data frame to store the summary results
summary_df <- data.frame(
  workplace_id = character(),
  unique_shifts_created = numeric(),
  total_shift_views = numeric(),
  total_shifts_claimed = numeric(),
  avg_pay_claimed_shifts = numeric(),
  avg_claimed_shift_start_hour = numeric(),
  stringsAsFactors = FALSE
)

# Loop through each unique workplace and calculate the requested metrics
for (id in all_workplace_ids) {
  # Filter data for the current workplace
  workplace_data <- clipboard %>%
    filter(WORKPLACE_ID == id)
  
  # 1. Count unique shifts created
  unique_shifts_created <- n_distinct(workplace_data$SHIFT_ID)
  
  # 2. Total views for all unique shifts
  total_shift_views <- workplace_data %>%
    filter(!is.na(OFFER_VIEWED_AT)) %>%
    nrow()
  
  # 3. Total shifts claimed
  total_shifts_claimed <- workplace_data %>%
    filter(!is.na(CLAIMED_AT)) %>%
    nrow()
  
  # Filter for claimed shifts to calculate pay and start time metrics
  claimed_shifts_data <- workplace_data %>%
    filter(!is.na(CLAIMED_AT))
  
  # 4. Average pay for shifts that were claimed
  avg_pay_claimed_shifts <- mean(claimed_shifts_data$pay, na.rm = TRUE)
  
  # 5. Average hour of day that claimed shifts started at
  avg_claimed_shift_start_hour <- mean(hour(claimed_shifts_data$SHIFT_START_AT), na.rm = TRUE)
  
  # Add the calculated metrics to the summary data frame
  summary_df <- rbind(summary_df, data.frame(
    workplace_id = id,
    unique_shifts_created = unique_shifts_created,
    total_shift_views = total_shift_views,
    total_shifts_claimed = total_shifts_claimed,
    avg_pay_claimed_shifts = round(avg_pay_claimed_shifts, 2),
    avg_claimed_shift_start_hour = round(avg_claimed_shift_start_hour, 2),
    stringsAsFactors = FALSE
  ))
}

# Export the final data frame to a CSV file
write.csv(summary_df, "workplace_summary_all.csv", row.names = FALSE)
cat(paste("Analysis complete. Results for all workplaces have been saved to 'workplace_summary_all.csv'.\n"))















# This script processes a list of specific workplace IDs to generate a summary of key shift metrics
# for each one. The final summary is exported to a CSV file.
# It requires the 'dplyr' and 'lubridate' packages for data manipulation.

# Install and load required packages
if (!require(lubridate)) {
  install.packages("lubridate")
  library(lubridate)
}
if (!require(dplyr)) {
  install.packages("dplyr")
  library(dplyr)
}

# --- Data Loading and Preparation Section ---
# This script assumes the 'clipboard' data frame is already loaded in the R environment.
# Note: This code assumes your data frame includes the columns:
# 'WORKPLACE_ID', 'SHIFT_ID', 'SHIFT_CREATED_AT', 'SHIFT_START_AT',
# 'OFFER_VIEWED_AT', 'CLAIMED_AT', 'IS_VERIFIED', 'PAY_RATE', 'CHARGE_RATE', and 'DURATION', 'SLOT'.
# Please ensure your 'clipboard' data frame has these columns.

# Define the specific workplace IDs from the provided image
target_workplace_ids <- c(
  "66f6fc534f4d6ca9b9c3254b", "6463e90ced386e01bbed93ce", "639787c1c2cdfe01b8da429d", 
  "6256fbc0913ce401ab50f0cf", "5fb83cf6b11198001654ac05", "651eb3b48ce9bd8761f57a78",
  "63ae106dcd901f01b67e6376", "5e87a3ee097f640016e1fd04", "62f1808d339f7c01b47edcef",
  "62feb0647dca5e01b458168e", "62fe7268db1e4101bab76c70", "64c7e5435df954ecfc20ee88",
  "64316d145665f001ba8ff5f9", "63517288a6775501b7fe1943", "5fa1ef2a2292080016c22137",
  "60c7b703745ac10166c679fa"
)

# Convert relevant columns to date-time objects
clipboard$SHIFT_CREATED_AT <- ymd_hms(clipboard$SHIFT_CREATED_AT)
clipboard$SHIFT_START_AT <- ymd_hms(clipboard$SHIFT_START_AT)
clipboard$OFFER_VIEWED_AT <- ymd_hms(clipboard$OFFER_VIEWED_AT)
clipboard$CLAIMED_AT <- ymd_hms(clipboard$CLAIMED_AT)

# Create an empty data frame to store the summary results
summary_df <- data.frame(
  workplace_id = character(),
  avg_created_at_hour = numeric(),
  avg_viewed_at_hour = numeric(),
  avg_start_hour = numeric(),
  avg_pay_rate = numeric(),
  avg_charge_rate = numeric(),
  most_common_slot = character(), 
  avg_duration = numeric(),
  avg_claimed_start_hour = numeric(),
  avg_claimed_pay_rate = numeric(),
  avg_claimed_charge_rate = numeric(),
  avg_view_to_claim_diff_minutes = numeric(),
  avg_create_to_view_diff_minutes = numeric(),
  claimed_shifts_verified_count = numeric(),
  stringsAsFactors = FALSE
)

# Loop through each specific workplace ID and calculate the requested metrics
for (id in target_workplace_ids) {
  # Filter data for the current workplace
  workplace_data <- clipboard %>%
    filter(WORKPLACE_ID == id)
  
  if (nrow(workplace_data) > 0) {
    # Data cleaning step to address the "multiple shift views dilemma".
    # This ensures that for each shift claimed by a worker, we only consider the
    # earliest 'OFFER_VIEWED_AT' timestamp to avoid skewing the averages.
    cleaned_claimed_data <- workplace_data %>%
      filter(!is.na(CLAIMED_AT)) %>%
      group_by(SHIFT_ID, WORKER_ID) %>%
      slice_min(OFFER_VIEWED_AT, with_ties = FALSE) %>%
      ungroup()
    
    # Calculate metrics for all shifts
    avg_created_at_hour <- mean(hour(workplace_data$SHIFT_CREATED_AT), na.rm = TRUE)
    
    # Use the cleaned data for the average viewed hour calculation
    avg_viewed_at_hour <- mean(hour(cleaned_claimed_data$OFFER_VIEWED_AT), na.rm = TRUE)
    
    avg_start_hour <- mean(hour(workplace_data$SHIFT_START_AT), na.rm = TRUE)
    avg_pay_rate <- mean(workplace_data$PAY_RATE, na.rm = TRUE)
    avg_charge_rate <- mean(workplace_data$CHARGE_RATE, na.rm = TRUE)
    
    # Most common slot
    slot_counts <- table(workplace_data$SLOT)
    most_common_slot <- names(which.max(slot_counts))
    if (length(most_common_slot) == 0) {
      most_common_slot <- NA
    }
    
    # Average duration
    avg_duration <- mean(workplace_data$DURATION, na.rm = TRUE)
    
    # The rest of the claimed shifts metrics now use the cleaned data.
    avg_claimed_start_hour <- mean(hour(cleaned_claimed_data$SHIFT_START_AT), na.rm = TRUE)
    avg_claimed_pay_rate <- mean(cleaned_claimed_data$PAY_RATE, na.rm = TRUE)
    avg_claimed_charge_rate <- mean(cleaned_claimed_data$CHARGE_RATE, na.rm = TRUE)
    
    # Time difference between offer viewed and claimed (in minutes) for claimed shifts
    avg_view_to_claim_diff_minutes <- mean(as.numeric(cleaned_claimed_data$CLAIMED_AT - cleaned_claimed_data$OFFER_VIEWED_AT, units = "mins"), na.rm = TRUE)
    
    # Time difference between shift created and offer viewed (in minutes) for claimed shifts
    avg_create_to_view_diff_minutes <- mean(as.numeric(cleaned_claimed_data$OFFER_VIEWED_AT - cleaned_claimed_data$SHIFT_CREATED_AT, units = "mins"), na.rm = TRUE)
    
    # Count of TRUE in IS_VERIFIED for claimed shifts
    claimed_shifts_verified_count <- cleaned_claimed_data %>%
      filter(IS_VERIFIED == TRUE) %>%
      nrow()
    
    # Add the calculated metrics to the summary data frame
    summary_df <- rbind(summary_df, data.frame(
      workplace_id = id,
      avg_created_at_hour = round(avg_created_at_hour, 2),
      avg_viewed_at_hour = round(avg_viewed_at_hour, 2),
      avg_start_hour = round(avg_start_hour, 2),
      avg_pay_rate = round(avg_pay_rate, 2),
      avg_charge_rate = round(avg_charge_rate, 2),
      most_common_slot = most_common_slot,
      avg_duration = round(avg_duration, 2),
      avg_claimed_start_hour = round(avg_claimed_start_hour, 2),
      avg_claimed_pay_rate = round(avg_claimed_pay_rate, 2),
      avg_claimed_charge_rate = round(avg_claimed_charge_rate, 2),
      avg_view_to_claim_diff_minutes = round(avg_view_to_claim_diff_minutes, 2),
      avg_create_to_view_diff_minutes = round(avg_create_to_view_diff_minutes, 2),
      claimed_shifts_verified_count = claimed_shifts_verified_count,
      stringsAsFactors = FALSE
    ))
  }
}

# Export the final data frame to a CSV file
write.csv(summary_df, "specific_workplace_summary.csv", row.names = FALSE)
cat(paste("Analysis complete. Results for the specified workplaces have been saved to 'specific_workplace_summary.csv'.\n"))


















# This script analyzes worker data to provide a summary of viewing habits,
# preferences, and claiming ratios. It calculates metrics such as average
# viewing time, most preferred slot and duration, average pay rate of
# claimed shifts, and the ratio of shifts viewed to claimed.
#
# It requires the 'dplyr' and 'lubridate' packages for data manipulation.

# Install and load required packages
if (!require(lubridate)) {
  install.packages("lubridate")
  library(lubridate)
}
if (!require(dplyr)) {
  install.packages("dplyr")
  library(dplyr)
}

# --- Data Loading and Preparation Section ---
# This script assumes the 'clipboard' data frame is already loaded in the R environment.
# Note: This code assumes your data frame includes the columns:
# 'WORKER_ID', 'SHIFT_CREATED_AT', 'OFFER_VIEWED_AT', 'CLAIMED_AT',
# 'PAY_RATE', 'DURATION', and 'SLOT'.
# Please ensure your 'clipboard' data frame has these columns.

# Convert relevant columns to date-time objects for proper time calculations
clipboard$SHIFT_CREATED_AT <- ymd_hms(clipboard$SHIFT_CREATED_AT)
clipboard$OFFER_VIEWED_AT <- ymd_hms(clipboard$OFFER_VIEWED_AT)
clipboard$CLAIMED_AT <- ymd_hms(clipboard$CLAIMED_AT)

# --- Data Analysis and Summary Generation Section ---

# Group the data by WORKER_ID and calculate the requested metrics.
# This approach creates a summary for each unique worker without
# showing individual shift-level details.
worker_summary_df <- clipboard %>%
  filter(!is.na(WORKER_ID)) %>% # Filter out any rows with missing worker IDs
  group_by(WORKER_ID) %>%
  summarise(
    # Average hour of day when workers view jobs
    avg_view_hour = mean(hour(OFFER_VIEWED_AT), na.rm = TRUE),
    
    # Most common slot preferred by the worker
    most_common_slot = {
      slot_counts <- table(SLOT)
      if (length(slot_counts) > 0) names(which.max(slot_counts)) else NA
    },
    
    # Average duration of shifts viewed by the worker
    avg_view_duration = mean(DURATION[!is.na(OFFER_VIEWED_AT)], na.rm = TRUE),
    
    # Average pay rate of shifts claimed by the worker
    avg_claimed_pay_rate = mean(PAY_RATE[!is.na(CLAIMED_AT)], na.rm = TRUE),
    
    # Average ratio of shifts viewed to shifts claimed
    # A value of 1 means all viewed shifts were claimed. A value < 1 means
    # fewer shifts were claimed than viewed. We handle cases where no shifts
    # were viewed to avoid division by zero.
    viewed_to_claimed_ratio = {
      viewed_count <- sum(!is.na(OFFER_VIEWED_AT))
      claimed_count <- sum(!is.na(CLAIMED_AT))
      if (viewed_count > 0) {
        claimed_count / viewed_count
      } else {
        NA
      }
    },
    
    .groups = 'drop' # Drop the grouping to return a normal data frame
  )

# Export the final summary to a CSV file
write.csv(worker_summary_df, "worker_summary.csv", row.names = FALSE)
cat(paste("Analysis complete. A summary of worker data has been saved to 'worker_summary.csv'.\n"))











# This script identifies instances where a single worker has multiple
# view timestamps for the same shift, which is useful for data validation.
# It requires the 'dplyr' and 'lubridate' packages for data manipulation.

# Install and load required packages
if (!require(dplyr)) {
  install.packages("dplyr")
  library(dplyr)
}
if (!require(lubridate)) {
  install.packages("lubridate")
  library(lubridate)
}

# --- Data Loading and Preparation Section ---
# This script assumes the 'clipboard' data frame is already loaded in the R environment.
# Note: This code assumes your data frame includes the columns:
# 'WORKER_ID', 'SHIFT_ID', and 'OFFER_VIEWED_AT'.
# Please ensure your 'clipboard' data frame has these columns.

# Convert relevant columns to date-time objects for proper time calculations
clipboard$OFFER_VIEWED_AT <- ymd_hms(clipboard$OFFER_VIEWED_AT)

# --- Data Analysis and Summary Generation Section ---

# First, remove rows with missing values in the key columns to ensure accuracy
clean_data <- clipboard %>%
  filter(!is.na(WORKER_ID) & !is.na(SHIFT_ID) & !is.na(OFFER_VIEWED_AT))

# Group the cleaned data by both WORKER_ID and SHIFT_ID
# Then, count the number of unique OFFER_VIEWED_AT timestamps within each group
duplicate_views <- clean_data %>%
  group_by(WORKER_ID, SHIFT_ID) %>%
  summarise(
    unique_views_count = n_distinct(OFFER_VIEWED_AT),
    .groups = 'drop' # Drop the grouping to return a normal data frame
  )

# Filter the results to show only the entries where the unique view count is greater than 1
duplicate_views <- duplicate_views %>%
  filter(unique_views_count > 1)

# --- Display Results and Export ---

# Check if the resulting data frame is empty
if (nrow(duplicate_views) == 0) {
  cat("Based on the data, no instances were found where a worker had multiple unique views for the same shift.")
} else {
  cat("The following table shows workers who have multiple unique views for the same shift:\n")
  print(duplicate_views)
  
  # Export the results to a CSV file for further analysis
  write.csv(duplicate_views, "multiple_views_per_shift.csv", row.names = FALSE)
  cat("\nAnalysis complete. The results have also been saved to 'multiple_views_per_shift.csv'.")
}


