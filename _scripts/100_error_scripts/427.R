# Jamaica (1989, 12)

# Although this election was run using single member district plurality, there's no information on the identity of the seat winner. Results are therefore imputed based on the vote variable.

dta <-
  impute_fptp_seats(
    dta = dta,
    id = 427,
    csts = c(4),
    votes = 'pv1'
  )


# The data contain only 58 of 60 constituencies. Manchester North Eastern is
# missing; Calvin S. Lyn (PNP) beat Audley Shaw (JLP) by 7,076 to 6,866. Codes 1
# and 60 are unused, so I give it code 60.
#
# https://en.wikipedia.org/wiki/1989_Jamaican_general_election#By_constituency
#
# The 60th constituency is also missing (a JLP win, given the official 45 PNP,
# 15 JLP and CLEA's 44 and 14). It is not in the Wikipedia table either and I
# have not been able to identify it (St. Andrew North Eastern or St. Catherine
# South Central are likely, as both appear in 1993 but not here).

template <- dta[dta$id == 427, ][c(1, 1), ]

template$cst <- 60
template$cst_n <- "manchester north eastern"
template$mag <- 1
template$pty <- c(2, 1)
template$pty_n <- c("people's national party", "jamaica labour party")
template$can <- c("calvin s. lyn", "audley shaw")
template$pev1 <- -990
template$pv1 <- c(7076, 6866)
template$vv1 <- sum(template$pv1)
template$pvs1 <- template$pv1 / template$vv1
template$seat <- c(1, 0)

dta <- dplyr::bind_rows(dta, template)

rm(template)
