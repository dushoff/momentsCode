library(shellpipes)
library(dplyr)
library(tidyr)
loadEnvironments()
comb2.int <- function(n, rep = FALSE){
  if(!rep){
    # e.g. n=3 => (1,2), (1,3), (2,3)
    x <- rep(1:n,(n:1)-1)
    i <- seq_along(x)+1
    o <- c(0,cumsum((n-2):1))
    y <- i-o[x]
  }else{
    # e.g. n=3 => (1,1), (1,2), (1,3), (2,2), (2,3), (3,3)
    x <- rep(1:n,n:1)
    i <- seq_along(x)
    o <- c(0,cumsum(n:2))
    y <- i-o[x]+x-1
  }
  return(rbind(x,y))
}
IBM_hist<- function(setBeta, seed = 10, popSize = 1e4, tProb = 1
                  ,tMax = 2e3, rel2peak, tpeak, setGamma = 1){
set.seed(seed)
df <- data.frame("num_case" = numeric(), "count" = numeric(),
                 "time" = numeric(), status = character()
                 )
popdf <- data.frame("status" = character(),
                    "tally" = numeric(),
                 "tCur" = numeric(),
                 "time" = character()
)

rateInds <-comb2.int(popSize)

# daily per-person interactions
dailyRate <- setBeta/tProb

# generate interaction rates by dyad
rateFrame <- rateInds |>
  rbind(dailyRate/(popSize-1)) |>
  t() |>
  data.frame()
names(rateFrame)<- c("ind1", "ind2", "mixRate")

# This is 10% more than the expected number of contacts up to tMax
toSim <- floor(0.55*dailyRate*popSize*tMax)

# make events
contTime <- cumsum(rexp(toSim,sum(rateFrame$mixRate)))
# link to contact matrix
contInd <- sample( 1:length(rateFrame$mixRate)
                            , size = toSim
                            , replace = TRUE
                            , rateFrame$mixRate)

# save as a data.frame (will be longer than necessary)
contactOrder <- cbind(t(rateInds)[ contInd,], contTime)



# We will also pre-compute infectious period
recDelay <- rexp(1:popSize, rate = setGamma)
# initialize infection time with a large number for logical testing
iTime <- rep(tMax, popSize)

# map integers to infection status
Sstate <- 1
Istate <- 2
Rstate <- 3
RorIstate <- 2.5
states <- rep(Sstate, popSize)
# initialize with one random infection
p0 <- sample(1:popSize, 1)
states[p0]<- Istate

# start the clock
tCur <- 0
iTime[p0] <- tCur

# keep track of cases per person and counts for each state
caseTally <- rep(0, popSize)

I <- sum(states == Istate)
S <- sum(states == Sstate)

# and Days
dayz <- 1
# half Days
halfDayz <- 1
####
# Think about if this gets params as inputs too.
times2scan <- c(tpeak*rel2peak)
print(times2scan)
poll <- 1
for(i in 1:nrow(contactOrder)){
  co <- contactOrder[i,]
# a bunch of stuff I want to do for each row...
  # check if anyone is infectious
  tCur <- co[3]
  cont <- states[co[1:2]] == Istate
  if(any(cont)){
        # see if anyone has already recovered
    recVec <- (iTime[co[1:2]] + recDelay[co[1:2]]) <= tCur
    # count them
    # if(sum(recVec>0)){cat("recovery")}
    I <- I - sum((cont) * (recVec))
    # remove them (this will needlessly update state from R to R sometimes)
    states[co[1:2]][recVec] <- Rstate
    # if one is infectious AND one is susceptible, lots to do
    if(any(states[co[1:2]] == Istate) & any(states[co[1:2]] == Sstate)){
      # first flip the coin
	  ## set tProb to 1 for now; more efficient and doesn't matter in this version
     if(rbinom(1,1, prob = tProb)){
       # cat("infection")
       # update cumulative state counters
        I <- I + 1
        S <- S - 1
        # count the win
        caseTally[co[1:2][states[co[1:2]] == Istate]] <- caseTally[co[1:2][states[co[1:2]] == Istate]] + 1

        # record the infection time
        iTime[co[1:2][states[co[1:2]] == Sstate]] <- tCur
        # update the states
        states[co[1:2][states[co[1:2]] == Sstate]] <- Istate
    }
  }
  }
  if(floor(tCur)>=dayz){
    dayz <- dayz + 1
  }
# check if a new poll should be run  
if(length(rel2peak) >=poll && tCur >= times2scan[[poll]] ){
  print(tCur)
  include_R_I <- states != Sstate
  curState <- ifelse(states == Sstate, Sstate,
                     ifelse(iTime+ recDelay <=tCur,
                         Rstate,
                         Istate))
  nIstate <- sum(curState == Istate)
  nRstate <- sum(curState == Rstate)
  popdf <- rbind(popdf,
                    data.frame(time = paste0(rel2peak[[poll]], "tpeak"),
                               tCur = tCur,
                               status = as.character(Rstate),
                               tally = nRstate)
                    , data.frame(time = paste0(rel2peak[[poll]], "tpeak"),
                                 tCur = tCur,
                                 status = as.character(Istate),
                                 tally = nIstate)
                 , data.frame(time = paste0(rel2peak[[poll]], "tpeak"),
                              tCur = tCur,
                              status = as.character(RorIstate),
                              tally = nIstate + nRstate)
                    )
  separate_status <- as.data.frame(table(num_cases = caseTally[include_R_I]
                      , status = curState[include_R_I])
                      , responseName = "count"
                      , stringsAsFactors = FALSE)
  I_R_status <- as.data.frame(table(num_cases = caseTally[include_R_I])
                                     , responseName = "count"
                                     , stringsAsFactors = FALSE
                                     )
                               
  if(nrow(I_R_status) > 0){
    I_R_status$status <- RorIstate
    separate_status <- subset(separate_status, count>0)
   separate_status$status <- as.numeric(separate_status$status)
  dfTemp <- rbind(separate_status, I_R_status)
  dfTemp$num_cases <- as.numeric(dfTemp$num_cases)
  dfTemp$time <- paste0(rel2peak[[poll]],"tpeak")
  df <- rbind(df, dfTemp)
  }
  poll <- poll + 1
}


 if(S == 0 | I == 0){
   cat(paste0("END!  day ", dayz
              , "; contact # ", i
              ,",  I = ", I
              , ", S = " , S
              , ", maxCases = ", max(caseTally)
              , ", beta = ", setBeta
              , "\n")
 )
   
   break}
}
dfTemp <- as.data.frame(table(caseTally[states !=Sstate]))  
names(dfTemp) <- c("num_cases", "count")
dfTemp$time <- "over"
dfTemp$status <- RorIstate
dfTemp$num_cases <- as.numeric(as.character(dfTemp$num_cases))
df <- rbind(df, dfTemp)
df$beta <- setBeta
popdf$beta <- setBeta
return(list(df = df, popdf = popdf))
}

s_info <- sessionInfo()
saveEnvironment()
