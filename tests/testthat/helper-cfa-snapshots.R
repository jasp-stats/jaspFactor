# lavaan 0.7 changed ordinal inference, the GFI and the reported test
# statistic. Keep the original references for runners still on 0.6.
cfaSnapshotName <- function(name) {
  if (utils::packageVersion("lavaan") >= "0.7-0") paste0(name, "-lavaan-0-7") else name
}
