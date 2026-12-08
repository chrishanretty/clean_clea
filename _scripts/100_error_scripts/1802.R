# Kenya (December, 2007)

# Kamukunji (cst 2) and Kilgoris (cst 141) have no votes or seats (-994).
#
# Kamukunji: the result was not declared until August 2008 because of a court
# case, when Simon Mbugua (PNU) was declared the winner. (The result was later
# annulled in January 2011.) Vote counts are not available, so votes stay -994.
#
# https://en.wikipedia.org/wiki/Kamukunji_Constituency

dta$seat[
  dta$id == 1802 &
    dta$cst == 2
] <- 0

dta$seat[
  dta$id == 1802 &
    dta$cst == 2 &
    dta$can == "SIMON MBUGUA"
] <- 1

# Kilgoris: the December 2007 poll was cancelled, and the seat was filled at a
# by-election on 11 June 2008 (won by Gideon Konchella, PNU). As no general
# election result exists, I leave the -994 coding in place, so the data sum to
# 209 of 210 seats.
#
# https://en.wikipedia.org/wiki/Kilgoris_Constituency
# https://en.wikipedia.org/wiki/2007_Kenyan_general_election
