
# Dominican Republic (May, 2002)

# Data come from:
# https://resultadoselectorales.jce.gob.do/boletines/2002/nivel2002.htm

# For some reason, seats are recorded as -990 where they should be zero

dta$seat[
  dta$id == 38 &
    dta$seat == -990
] <- 0


# In santo domingo 3, only four seats are listed as being attributed to a party.
# It's hard to tell which party received the fifth seat, but reimplementing the
# allocation using D'Hondt (as the documentation suggests) implies that the
# "partido reformista social cristiano" should have received 2 seats, not 1.
#
# https://resultadoselectorales.jce.gob.do/boletines/2002/jce/Result/web/A011.html
#
# electoral::seats_ha(
#   parties = peek(38, 43)$pty_n,
#   votes = peek(38, 43)$pv1,
#   n_seats = 5,
#   method = "dhondt"
# )

dta$seat[
  dta$id == 38 &
    dta$cst == 43 &
    dta$pty == 53
] <- 2


# Pedernales has a magnitude of 2, not 5. Seats were allocated at one per
# 50,000 inhabitants with a minimum of two, and Pedernales is the smallest
# province (CLEA also gives it 2 seats in 2006). CLEA's party totals (PRD 72,
# PLD 42, PRSC 38) exceed the official totals (PRD 73, PLD 41, PRSC 36) by
# exactly the extra PLD and PRSC seats recorded here. D'Hondt with 2 seats gives
# both to the PRD (4,104 votes v. 1,846 and 1,707).
#
# https://en.wikipedia.org/wiki/2002_Dominican_Republic_parliamentary_election

dta$mag[
  dta$id == 38 &
    dta$cst == 23
] <- 2

dta$seat[
  dta$id == 38 &
    dta$cst == 23
] <- 0

dta$seat[
  dta$id == 38 &
    dta$cst == 23 &
    dta$pty == 55
] <- 2

# This leaves 149 seats. The remaining discrepancy is one PRD seat in an
# unidentified circunscripción (likely one whose magnitude is one too low). I
# have not been able to find a per-circunscripción breakdown to identify it.
