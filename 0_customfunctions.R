#Function to dummy code multiple select variables (created by Claude)
split_multiselect <- function(data, var) {
  data %>%
   select(Participant_ID, response = all_of(var)) %>%
    drop_na(response) %>%
    separate_rows(response, sep = ",") %>%
    pivot_wider(
      names_from = response,
      values_from = response,
      values_fill = list(response = "0")) %>%
    mutate(across(-Participant_ID, ~ as.factor(as.numeric(. != "0")))) %>%
    rename_with(~ str_c(var, "_", .), -Participant_ID)
}

#Function to make demographics frequency tables that works with either single-select or multiple-select variables
#single-select: counts and percent of each response
#multiple-select: n and percent selecting each response (assumes dummy coding)
demo_freq <- function(data, var) {
  dummy_cols <- str_subset(names(data), str_c("^", var, "_[0-9]+$"))
  total_n <- nrow(data)
  
  if (length(dummy_cols) > 0) {
    #Multiple-select: percent of all rows, including NAs
    answered_n <- sum(rowSums(!is.na(data[dummy_cols])) > 0)
    
    result <- data %>%
      summarize(across(all_of(dummy_cols),
                       list(n = ~ sum(. == 1, na.rm = TRUE),
                            percent = ~ sum(. == 1, na.rm = TRUE) / total_n * 100)))
  } else {
    #Single-select: NAs stay in as their own row
    answered_n <- sum(!is.na(data[[var]]))
    
    result <- data %>%
      count(across(all_of(var))) %>%
      mutate(percent = n / total_n * 100)
  }
  
  result %>% mutate(answered_n = answered_n, total_n = total_n)
}