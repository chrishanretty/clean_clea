### Portugal (October 1980)

### Data from https://en.wikipedia.org/wiki/1980_Portuguese_legislative_election

patch <- readr::read_csv(here::here("_data",
                                    "man",
                                    "prt_1980.csv"),
                         show_col_types = FALSE)

### Table contains information on seats won by
### AD / Alianca Democraticá (5001)
### FRS / Frente Republicana e Socialista (5004)
### APU / Alianca Povo Unido (5002)
### PSD / partido social democrata (7)
### PS / partido socialista (8)
### UDP / União Democrática Popular (51)

### Patch magnitudes first
patch_mags <- patch[, c("cst", "mag")]
### Use CLEA election id
patch_mags$id <- 554

if (anyDuplicated(patch_mags[, c("cst")])) {
    stop("Duplicate entries in patches for Portugal 1980")
}

dta <- dta |>
    left_join(patch_mags,
              by = join_by(id, cst),
              suffix = c("", ".patched"),
              relationship = "many-to-one") |>
    mutate(mag = case_when((is.na(mag) | mag == -990) ~ mag.patched,
                           TRUE ~ mag)) |>
    select(-mag.patched)

rm(patch_mags)

## Now patch party totals
parties <- c("AD", "FRS", "APU", "PSD", "PS", "UDP")
parties <- paste0(parties, "_mandate")

patch <- patch |>
    dplyr::mutate(across(all_of(parties), \(x) coalesce(x, 0L))) |>
    dplyr::select(cst, all_of(parties)) |>
    tidyr::pivot_longer(cols = all_of(parties),
                        values_to = "seat") |>
    dplyr::mutate(pty = case_when(
                           name == "AD_mandate" ~ 5001,
                           name == "FRS_mandate" ~ 5004,
                           name == "APU_mandate" ~ 5002,
                           name == "PSD_mandate" ~ 7,
                           name == "PS_mandate" ~ 8,
                           name == "UDP_mandate" ~ 51
                           )) |>
    dplyr::select(cst, pty, seat) |>
    dplyr::group_by(cst, pty) |>
    dplyr::summarize(seat = sum(seat), .groups = "drop") |>
    dplyr::mutate(id = 554)

dta <- dta |>
    dplyr::left_join(patch,
              by = join_by(id, cst, pty),
              suffix = c("", ".patch"),
              relationship = "one-to-one") |>
    dplyr::mutate(seat = case_when((is.na(seat) | seat == -990) ~ seat.patch,
                            TRUE ~ seat)) |>
    dplyr::select(-seat.patch)

rm(patch)




### Seats still missing after the patch -----------------------------------
###
### After the patch above, CLEA sums to 247 of 250 seats.
### Source: https://pt.wikipedia.org/wiki/Elei%C3%A7%C3%B5es_legislativas_portuguesas_de_1980
###
### 1. Azores (14) and Madeira (15): the Partido Socialista ran alone here, not
###    as part of the FRS (pt.wiki footnote: PS "concorreu sozinho" in the
###    Azores, Madeira, Europe and Fora da Europa). CLEA labels the PS list as
###    FRS (5004), so the patch's PS seat had nowhere to go. PS won 1 seat in
###    each (27.3% and 16.5%).

dta$pty_n[
  dta$id == 554 &
    dta$cst %in% c(14, 15) &
    dta$pty == 5004
] <- "Partido Socialista"

dta$pty[
  dta$id == 554 &
    dta$cst %in% c(14, 15) &
    dta$pty == 5004
] <- 8

dta$seat[
  dta$id == 554 &
    dta$cst %in% c(14, 15) &
    dta$pty == 8
] <- 1

### 2. Lisbon (11): UDP won 1 of 56 seats with 22,935 votes (1.7%), but its
###    votes are in the "others" row. Split UDP out of "others" and give it the
###    seat.

udp_votes <- 22935

lisbon_others <- dta$id == 554 & dta$cst == 11 & dta$pty == 4000

udp_row <- dta[lisbon_others, ]
udp_row$pty <- 51
udp_row$pty_n <- "União Democrática Popular"
udp_row$pv1 <- udp_votes
udp_row$seat <- 1

dta$pv1[lisbon_others] <- dta$pv1[lisbon_others] - udp_votes

dta <- dplyr::bind_rows(dta, udp_row)

dta <- dta |>
  dplyr::mutate(
    pvs1 = dplyr::if_else(
      id == 554 & cst == 11 & pty %in% c(51, 4000) & vv1 > 0,
      pv1 / vv1,
      pvs1
    )
  )

rm(udp_votes, lisbon_others, udp_row)
