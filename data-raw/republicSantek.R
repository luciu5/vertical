# Loudermilk, Sheu and Taragin (2023), Table 2. Keep internal zeros here.
republicSantek <- data.frame(
  disposal = c("Republic", rep(c("Santek", "WasteConn"), each = 4)),
  collection = c("Republic", "Republic", "Santek", "WM-ADS", "Regional",
                 "Republic", "WasteConn", "WM-ADS", "Regional"),
  volume = c(165, 34, 218, 30, 30, 19, 48, 17, 17),
  disposalPrice = c(42, 36, 16, 36, 36, 25, 11, 25, 25),
  disposalMargin = c(0, 20, 0, 20, 20, 14, 0, 14, 14),
  collectionMargin = c(44, rep(NA_real_, 8)),
  collectionPrice = c(179, 173, 134, 221, 221, 162, 110, 210, 210)
)
save(republicSantek, file = "data/republicSantek.rda", version = 2)
