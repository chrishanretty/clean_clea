
# Colombia (March, 2010)

# Data from:
#
# https://es.wikipedia.org/wiki/Elecciones_legislativas_de_Colombia_de_2010#Resultados_Generales_por_Departamentos

# In Caqueta, Partido Liberal Colombiano and Partido Social De Unidad Nacional
# won one seat each

dta$seat[
  dta$id == 1172 &
    dta$cst == 8 &
    dta$pty == 99
] <- 1

dta$seat[
  dta$id == 1172 &
    dta$cst == 8 &
    dta$pty == 102
] <- 1


# In Narino, Partido Social De Unidad Nacional, Partido Liberal Colombiano, and
# Partido De Integración Nacional won 1 seat, not 2

dta$seat[
  dta$id == 1172 &
    dta$cst == 22 &
    dta$pty == 102
] <- 1

dta$seat[
  dta$id == 1172 &
    dta$cst == 22 &
    dta$pty == 99
] <- 1

dta$seat[
  dta$id == 1172 &
    dta$cst == 22 &
    dta$pty == 119
] <- 1


# In Valle, Partido De Integración Nacional won 2 seats, not 1

dta$seat[
  dta$id == 1172 &
    dta$cst == 31 &
    dta$pty == 95
] <- 2


# Caldas had 5 seats, not 2 (as in 2006). The Partido Social de Unidad Nacional
# and Partido Conservador Colombiano won 2 each and the Partido Liberal
# Colombiano won 1 (Penagos, Quintero; Mesa, Londoño; Franco). D'Hondt on the
# recorded votes gives the same result.
#
# https://es.wikipedia.org/wiki/Elecciones_legislativas_de_Colombia_de_2010

dta$mag[
  dta$id == 1172 &
    dta$cst == 7
] <- 5

dta$seat[
  dta$id == 1172 &
    dta$cst == 7 &
    dta$pty %in% c(102, 95)
] <- 2

dta$seat[
  dta$id == 1172 &
    dta$cst == 7 &
    dta$pty == 99
] <- 1

# This gives the full 161 territorial seats. The special constituencies
# (afro-descendant 2, indigenous 1, abroad 1) are not in the CLEA data for this
# election and are not added here.
