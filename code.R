onp = read.csv("onenationproj.csv", stringsAsFactors = TRUE)

onp = onp[1:14,c(2:3,5:6,8:10)]

onp.reg = lm(One.Nation ~., data = onp)
summary(onp.reg)

onp2 = read.csv("onenationproj.csv", stringsAsFactors = TRUE)
onp2 = onp2[,c(2:3,5:6,8:10)]

predict(onp.reg, onp2, interval = "prediction", level=0.95)

candidates26 = read.csv("2026candidates.csv")
library(dplyr)

res = left_join(candidates26, agg, by=c("Electorate", "Party.name"))
head(res)

cands = read.csv("candidates.csv")

swings = read.csv("swings.csv")
swings$Add.Swing = swings$Poll-swings$Prev
swings$Times.Swing = swings$Poll/swings$Prev
swings = swings[,1:3]
candswings = left_join(cands, swings, by="PartyCode")


candswings$Raw.Pred = ((candswings$Percentage + candswings$Add.Swing/100)+(candswings$Percentage*candswings$Times.Swing))/2
for (i in 1:nrow(candswings)){
  candswings[i,14] = max(candswings[i,14],0.01)
}

candswings$Raw.Pred = ifelse(candswings$Incumbency == "Incumbent", candswings$Raw.Pred * 1.05, candswings$Raw.Pred)
candswings$Raw.Pred = ifelse(candswings$Incumbency == "Open", candswings$Raw.Pred * 0.95, candswings$Raw.Pred)
agg2 = aggregate(Raw.Pred ~ Electorate, data = candswings, FUN=sum)

candswings = left_join(candswings, agg2, by="Electorate")

candswings$FirstPref = candswings$Raw.Pred.x/candswings$Raw.Pred.y



calculateprefs = function(seat) {
  seatcount = candswings[candswings$Electorate == seat,]
  sorted = sort_by.data.frame(seatcount, seatcount$FirstPref, decreasing=TRUE)
  
  topthree = sorted[1:3,]$PartyCode
  topthree = c("Party", topthree)
  
  prefs = read.csv("prefflows.csv")
  
  #for (m in 1:nrow(prefs)){
  #  for (n in 2:ncol(prefs)){
  #    prefs[m,n] = prefs[m,n] * ((runif(1)/2)+1)
  #  }
  #}
  
  flows = prefs[,topthree]
  flows$Sums = rowSums(flows[,2:4])
  
  sorted$AfterPref = sorted$FirstPref
  
  for (i in 4:nrow(seatcount)){
    voteshare = sorted[i,17]
    #print(voteshare)
    fromparty = sorted[i,11]
    #print(fromparty)
    partyrow = (flows[flows$Party == fromparty,])
    for (j in 1:3){
      toparty = sorted[j,11]
      sorted[j,17] = sorted[j,17] + voteshare *  partyrow[[toparty]]/partyrow$Sums
      sorted[i,17] = sorted[i,17] - voteshare *  partyrow[[toparty]]/partyrow$Sums
    }
    sorted[i,17] = round(sorted[i,17],3)
  }
  
  sorted = sort_by.data.frame(sorted, sorted$AfterPref, decreasing=TRUE)
  
  toptwo = sorted[1:2,]$PartyCode
  toptwo = c("Party", toptwo)
  flows = prefs[,toptwo]
  flows$Sums = rowSums(flows[,2:3])
  
  voteshare = sorted[3,17]
  #print(voteshare)
  fromparty = sorted[3,11]
  #print(fromparty)
  partyrow = (flows[flows$Party == fromparty,])
  for (k in 1:2){
    toparty = sorted[k,11]
    sorted[k,17] = sorted[k,17] + voteshare *  partyrow[[toparty]]/partyrow$Sums
    sorted[3,17] = sorted[3,17] - voteshare *  partyrow[[toparty]]/partyrow$Sums
  }
  
  sorted = sort_by.data.frame(sorted, sorted$AfterPref, decreasing=TRUE)
  #print(sorted[,c(2,4,11,16)])
  print(sorted[1:2,c(2,5,11,17)])
  #print(colnames(sorted))
  return(sorted[1,11])
}

calculateprefs("Kew")

predictvic = function() {

  predictedwinners = data.frame(Electorate=character(), Winner=character())
  
  for (i in 1:length(unique(candswings$Electorate))){
    newrow = data.frame(Electorate = unique(candswings$Electorate)[i], Winner=calculateprefs(unique(candswings$Electorate)[i]))
    predictedwinners = rbind(predictedwinners, newrow)
  }
  
  predictedwinners
  
  
  return(table(factor(predictedwinners$Winner,levels=c("ALP","GRN","LNP","ON","OTH"))))
}

calculateprefs("Pakenham")

for (i in 1:10){
print(rnorm(1,0,3))
}

randomise = function() {
  cands = read.csv("candidates.csv")
  
  swings = read.csv("swings.csv")
  swings$Poll = swings$Poll + rnorm(1,0,1.5)
  swings[swings$PartyCode=="ON",]$Poll = swings[swings$PartyCode=="ON",]$Poll + rnorm(1,0,3)
  swings$Add.Swing = swings$Poll-swings$Prev
  swings$Times.Swing = swings$Poll/swings$Prev
  swings = swings[,1:3]
  
  candswings = left_join(cands, swings, by="PartyCode")
  
  candswings$Raw.Pred = ((candswings$Percentage + candswings$Add.Swing/100)+(candswings$Percentage*candswings$Times.Swing))/2
  for (i in 1:nrow(candswings)){
    candswings[i,14] = max(candswings[i,14],0.01)
    if (candswings[i,14]>0.1) {
      candswings[i,14] = candswings[i,14]+max(min(rnorm(1,0,0.05),0.1),-0.1)
      }
  }
  
  candswings$Raw.Pred = ifelse(candswings$Incumbency == "Incumbent", candswings$Raw.Pred * 1.05, candswings$Raw.Pred)
  candswings$Raw.Pred = ifelse(candswings$Incumbency == "Open", candswings$Raw.Pred * 0.95, candswings$Raw.Pred)
  agg2 = aggregate(Raw.Pred ~ Electorate, data = candswings, FUN=sum)
  
  candswings = left_join(candswings, agg2, by="Electorate")
  
  candswings$FirstPref = candswings$Raw.Pred.x/candswings$Raw.Pred.y
  return(candswings)
}

df = data.frame(ALP = integer(), GRN = integer(), LNP=integer(), ON=integer(), OTH=integer())


for (i in 1:100) {
  candswings = randomise()
  sim = t(invisible(predictvic()))
  sim = as.data.frame.matrix(sim)
  df = rbind(df,sim)
  print(i)
}

df


summary(df)

candswings = randomise()
sim = t(invisible(predictvic()))
sim

predictseats = function() {
  
  predictedwinners = data.frame(Electorate=character(), Winner=character())
  
  for (i in 1:length(unique(candswings$Electorate))){
    newrow = data.frame(Electorate = unique(candswings$Electorate)[i], Winner=calculateprefs(unique(candswings$Electorate)[i]))
    predictedwinners = rbind(predictedwinners, newrow)
  }
  
  predictedwinners
  
  
  return(predictedwinners)
}


seatwinners = predictseats()
seatwinners = t(seatwinners)
colnames(seatwinners) = as.character(seatwinners[1, ])
seatwinners= seatwinners[2,]
seatwinners = t(as.data.frame(seatwinners))


for (i in 2:1000) {
  candswings = randomise()
  sw = predictseats()
  sw = t(sw)
  colnames(sw) = as.character(sw[1, ])
  sw= sw[2,]
  sw = t(as.data.frame(sw))
  seatwinners = rbind(seatwinners,sw)
  print(i)
}

seatwinners = as.data.frame(seatwinners)

swdf = data.frame()
for (i in 1:88){
  #print(colnames(seatwinners)[i])
  seatsplit = (table(factor(seatwinners[[colnames(seatwinners)[i]]],levels=c("ALP","GRN","LNP","ON","OTH","OTHL","OTHR","OTHT"))))
  swdf = rbind(swdf, seatsplit)
}

colnames(swdf) = c("ALP","GRN","LNP","ON","OTH","OTHL","OTHR","OTHT")
swdf$OTHERS = swdf$OTH + swdf$OTHL + swdf$OTHR + swdf$OTHT
swdf = swdf[,c(1:4,9)]
swdf$Electorate = colnames(seatwinners)

write.csv(swdf, file = "seat_distribution10000.csv")

