
# Jamaica (April, 1962)

# Data from:
#
# https://ecj.com.jm/wp-content/uploads/2017/07/19620410generaldetailed.pdf

# In clarendon north western, the jamaica labour party won

dta$seat[
  dta$id == 421 &
    dta$cst == 2 &
    dta$pty == 2
] <- 0

dta$seat[
  dta$id == 421 &
    dta$cst == 2 &
    dta$pty == 1
] <- 1


# In clarendon south western and st. andrew central, seats are coded -990. The
# winners are clear from the votes (JLP 8,346 v. 4,069; PNP 10,306 v. 8,696),
# which gives the official 26 JLP, 19 PNP.

dta <-
  impute_fptp_seats(
    dta = dta,
    id = 421,
    csts = c(4, 16),
    votes = 'pv1'
  )
