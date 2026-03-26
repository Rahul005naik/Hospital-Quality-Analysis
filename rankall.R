rankall <- function(outcome, num = "best") {
  
  data <- read.csv("outcome-of-care-measures.csv", colClasses = "character")
  
  if (outcome == "heart attack") {
    col <- 11
  } else if (outcome == "heart failure") {
    col <- 17
  } else if (outcome == "pneumonia") {
    col <- 23
  } else {
    stop("invalid outcome")
  }
  
  states <- sort(unique(data$State))
  result <- data.frame(hospital = character(length(states)),
                       state = states,
                       stringsAsFactors = FALSE)
  
  for (i in seq_along(states)) {
    
    state_data <- data[data$State == states[i], ]
    state_data[, col] <- as.numeric(state_data[, col])
    state_data <- state_data[!is.na(state_data[, col]), ]
    
    state_data <- state_data[order(state_data[, col], state_data$Hospital.Name), ]
    
    if (num == "best") {
      result$hospital[i] <- state_data$Hospital.Name[1]
    } else if (num == "worst") {
      result$hospital[i] <- state_data$Hospital.Name[nrow(state_data)]
    } else {
      if (num > nrow(state_data)) {
        result$hospital[i] <- NA
      } else {
        result$hospital[i] <- state_data$Hospital.Name[num]
      }
    }
  }
  
  return(result)
}