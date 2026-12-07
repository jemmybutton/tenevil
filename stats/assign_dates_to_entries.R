allFiles <- read.csv("file_properties.csv")
datedEntries <- read.csv("dating.csv")

datedEntries$diff <- c(1, sapply(1:(nrow(datedEntries) - 1), function(x){
  datedEntries$fill_in_after[x] -> currentState
  dA <- datedEntries$day_within_year[x+1] - datedEntries$day_within_year[x]
  dB <- datedEntries$day_total_one[x+1] - datedEntries$day_total_one[x]
  dC <- datedEntries$day_total_two[x+1] - datedEntries$day_total_two[x]
  if(is.na(dB) & !is.na(dC)){
    dBC <- dC
  } else if(!is.na(dB) & is.na(dC)){
    dBC <- dB
  } else {
    dBC <- NA
  }
  if (currentState == 0) { # 0 — add one day, regardless of the counter values
    rv <- 1
  } else if (currentState == -1) { # -1 — don't add days, regardless of the counter values
    rv <- 0
  } else if (currentState == 1 | currentState == 2) { # 1 or 2 — add as many days as counters suggest
    if (!is.na(dA) & !is.na(dBC)){
      if (dA == dBC) {
        rv <- dA
      } else {
        rv <- NA # if counters disagree explicitly return NA
      }
    } else {
      rv <- dA
    }
  } else if (currentState == 3) { # 3 — add days according to the year counter
    rv <- dA
  } else if (currentState == 4) { # 4 — add days according to a totals counter
    rv <- dBC
  } else if (currentState == 5) { # 5 — same as 0, but between files
    rv <- 1
  } else if (currentState == 6) { # 6 — same as -1, but between files
    rv <- 0
  } else if (currentState == 7) { # 7 — used between files, find totals counter in the next file, and add as many days as needed for totals counters to  match (used once)
    nextSubset <- datedEntries[datedEntries$N == datedEntries$N[x+1],]
    earliestDayTotal <- min(which(!is.na(nextSubset$day_total_one)))
    rv <- nextSubset$day_total_one[earliestDayTotal] - datedEntries$day_total_one[x] - nextSubset$day_within_year[earliestDayTotal] + nextSubset$day_within_year[1]
  }
  rv
}))

datedEntries$recDay <- cumsum(datedEntries$diff)

datedEntries$possible_date <- as.Date(datedEntries$possible_date, format = "%Y-%m-%d")

allFiles$earliest_date <- as.Date(allFiles$earliest_date, format = "%Y-%m-%d")

datedEntries$recDate <- as.Date(sapply(1:nrow(datedEntries), function(x){
  if (!is.na(datedEntries$possible_date[x])){
    rv <- datedEntries$possible_date[x]
  } else {
    nextDate <- min(which(!is.na(datedEntries$possible_date[x:nrow(datedEntries)])), na.rm = T) + x - 1
    previousDate <- max(which(!is.na(datedEntries$possible_date[1:x])), na.rm = T)
    if (is.infinite(previousDate)){
      rv <- datedEntries$possible_date[nextDate] - (datedEntries$recDay[nextDate] - datedEntries$recDay[x])
    } else if (is.infinite(nextDate)){
      rv <- datedEntries$possible_date[previousDate] - (datedEntries$recDay[previousDate] - datedEntries$recDay[x])
    } else {
      rv <- datedEntries$possible_date[previousDate] +
        (datedEntries$possible_date[nextDate] - datedEntries$possible_date[previousDate]) *
        ((datedEntries$recDay[x] - datedEntries$recDay[previousDate])/(datedEntries$recDay[nextDate] - datedEntries$recDay[previousDate]))
    }
  }
  rv
}))

write.csv(datedEntries,"dating_processed.csv")
