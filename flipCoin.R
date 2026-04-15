#' Flipping a Coin
#'
#' @description
#' Create a function that simulates a coin flip
#'
#' @param headProb num The probability of getting a heads
#'-
#'
#' @returns The value "Heads" or "Tails" as the result of the coint flip
#'
#' @details
#' This function will simulate a coin flip where the user controls the
#' probability of gettings a heads. Allowing for a fair and unfair coin
#'
flipCoin <- function(headProb = 0.5){
  #Calculate prob tail
  tailsProb <- 1 - headProb
  #Call the sample function
  resultFlip <- sample(x = c("Heads", "Tails"), size = 1, prob = c(headProb, tailsProb))
  #Retrun tehe output
  return(resultFlip)
}
#'
#'Run my function
#'Test my function