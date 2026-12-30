# 10_programmes.R -- Children's farm work and harvests in years in which a household receives the government cash
#   transfer, a job in public works or an input coupon.
# Input:  children.rds, households.rds, farms.rds, programmes.rds
# Output: programmes_panel.csv (same households over time, and check with the next round),
#         programmes_cross.csv (neighbours in the cross-sections of 2016, 2019 and 2024)

source("code/00_setup.R")
source("code/00_functions_programmes.R")
Z <- readRDS(file.path(CLEAN, "farms.rds"))
Q <- merge(kids_by_household(), Z[, .(s, hid, ly)], by = c("s", "hid"), all.x = TRUE)
P <- in_panel(Q, c("farm_days", "farm_any", "ly"))
fwrite(P, file.path(EST, "programmes_panel.csv"))
print(P)
W <- in_cross(c("farm_days", "farm_any"))
fwrite(W, file.path(EST, "programmes_cross.csv"))
print(W)
