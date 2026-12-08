# New Zealand (July, 1984)

# The data contain 93 of 95 electorates. Waipa and Wairarapa are missing.
#
# Wairarapa: Reg Boorman (Labour) gained the seat from Ben Couch (National).
# 21,351 votes cast, 22,589 electors.
#
# https://en.wikipedia.org/wiki/Wairarapa_(electorate)
# https://en.wikipedia.org/wiki/1984_New_Zealand_general_election

template <- dta[dta$id == 840, ][rep(1, 4), ]

template$cst <- max(dta$cst[dta$id == 840]) + 1
template$cst_n <- "wairarapa"
template$mag <- 1
template$pty <- c(34, 49, 56, 77)
template$pty_n <- c("labour", "national", "new zealand party", "social credit")
template$can <- c("reg boorman", "ben couch", "simon bliss", "m c jury")
template$pev1 <- 22589
template$pv1 <- c(9009, 8615, 2908, 819)
template$vv1 <- sum(template$pv1)
template$pvs1 <- template$pv1 / template$vv1
template$seat <- c(1, 0, 0, 0)

dta <- dplyr::bind_rows(dta, template)

rm(template)

# Waipa: Katherine O'Regan (National) held the seat with a majority of 5,667
# over Anthony H. Allen (Labour). I have not found candidate vote counts.
# Adding the electorate with missing votes would drop the whole election from
# the simple-systems subset (004 drops elections with any missing votes), so I
# do not add it. The data therefore sum to 94 of 95 seats.
