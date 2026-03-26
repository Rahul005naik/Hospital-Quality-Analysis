best <- function(state, outcome) {
  
  data <- read.csv("outcome-of-care-measures.csv", colClasses = "character")
  
  if (!(state %in% data$State)) {
    stop("invalid state")
  }
  
  if (outcome == "heart attack") {
    col <- 11
  } else if (outcome == "heart failure") {
    col <- 17
  } else if (outcome == "pneumonia") {
    col <- 23
  } else {
    stop("invalid outcome")
  }
  
  state_data <- data[data$State == state, ]
  state_data[, col] <- as.numeric(state_data[, col])
  state_data <- state_data[!is.na(state_data[, col]), ]
  
  state_data <- state_data[order(state_data[, col], state_data$Hospital.Name), ]
  
  return(state_data$Hospital.Name[1])
}