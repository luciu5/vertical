# FTC v. Tempur Sealy, Document 515. Run from the vertical root.
# Pages 92-93, defense exhibits 5976 and 5977. Shares of units >= $2,000.
tempurSealy <- list(
  shares = c(combined = .163, thirdParty = .088, otherRetailers = .749),
  # Page 80, FTC expert PDX5 slide 46. Price changes in percent,
  # annual consumer harm in millions of dollars. SSB = Serta Simmons.
  benchmarks = data.frame(
    scenario = c("None", "Partial SSB", "Full SSB", "Full SSB and Purple",
                 "Partial bargaining"),
    priceLow = c(5.7, 6.5, 9.3, 12.7, 7.1),
    priceHigh = c(6.3, 7.3, 10.7, 15.3, 7.1),
    harmLow = c(279, 308, 411, 534, 347),
    harmHigh = c(314, 352, 481, 625, 347)
  )
)
save(tempurSealy, file = "data/tempurSealy.rda", version = 2)
