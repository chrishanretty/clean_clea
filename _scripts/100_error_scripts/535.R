### Norway (October 1933)

### Data from https://en.wikipedia.org/wiki/1933_Norwegian_parliamentary_election

patch <- readr::read_csv(here::here("_data",
                                    "man",
                                    "nor_1933.csv"),
                         show_col_types = FALSE) |>
    dplyr::rename_with(trimws)

### Table contains information on seats won by
### Ap / Det norske Arbeiderparti (5)
### H–FV / Høyre og Frisinnede Venstre (12)
### V / Venstre (25)
### B / Bondepartiet (3)
### RF / Radikale Folkeparti (18)
###
### The data file also records single seats for Frisinnede Venstre (FV),
### Samfundspartiet (Sfp) and Kristelig Folkeparti (KrF). CLEA has no party
### code for any of these in 1933, so they cannot be patched onto the
### existing rows and are omitted here. (The patch template only updates
### existing CLEA rows; it does not add new ones.)

### Patch magnitudes first
patch_mags <- patch[, c("cst", "mag")]
### Use CLEA election id
patch_mags$id <- 535

if (anyDuplicated(patch_mags[, c("cst")])) {
    stop("Duplicate entries in patches for Norway 1933")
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
parties <- c("Ap", "H–FV", "V", "B", "RF")


patch <- patch |>
    dplyr::mutate(across(all_of(parties), \(x) coalesce(x, 0L))) |>
    dplyr::select(cst, all_of(parties)) |>
    tidyr::pivot_longer(cols = all_of(parties),
                        values_to = "seat") |>
    dplyr::mutate(pty = case_when(
                      name == "Ap" ~ 5,
                      name == "H–FV" ~ 12,
                      name == "V" ~ 25,
                      name == "B" ~ 3,
                      name == "RF" ~ 18,
                      )) |>
    dplyr::select(cst, pty, seat) |>
    dplyr::group_by(cst, pty) |>
    dplyr::summarize(seat = sum(seat), .groups = "drop") |>
    dplyr::mutate(id = 535)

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
### After the patch above, CLEA sums to 146 of 150 seats. The four missing
### seats belong to small parties that either have no row of their own in CLEA
### or are mislabelled. Representatives from
### https://no.wikipedia.org/wiki/Liste_over_stortingsrepresentanter_1934%E2%80%931936
###
### 1. Kjøpstedene i Sør- og Nord-Trøndelag (cst 10): Rudolf Falck Ræder,
###    Frisinnede Folkeparti. In 1933 CLEA codes a party "radikale folkeparti"
###    (pty 18) in nine mainly urban constituencies (incl. cst 10) but not in
###    Oppland, even though Radikale Folkeparti's only 1933 seat (Alf Mjøen) was
###    won in Oppland, and in 1930 pty 18 stood only in Oppland and Telemark.
###    The 1933 pty 18 lists are therefore Frisinnede Folkeparti, which CLEA
###    codes as pty 9 in 1936. Recode, and give the cst 10 list its seat.

dta$pty_n[dta$id == 535 & dta$pty == 18] <- "frisinnede folkeparti"
dta$pty[dta$id == 535 & dta$pty == 18] <- 9

dta$seat[
  dta$id == 535 &
    dta$cst == 10 &
    dta$pty == 9
] <- 1

### 2. Bergen (cst 3): Bertram Dybwad Brochmann, Samfundspartiet.
###    Samfundspartiet's votes are in the "others" row. D'Hondt with that row
###    treated as a single list reproduces the 2-1-1-1 result exactly.
### 3. Hordaland (cst 16): Nils Lavik, Kristelig Folkeparti (in "others").
### 4. Oppland (cst 22): Alf Mjøen, Radikale Folkeparti (in "others").
###
### These rows still aggregate any other minor lists, so I give the seat to the
### "others" row rather than relabelling it.

dta$seat[
  dta$id == 535 &
    dta$cst %in% c(3, 16, 22) &
    dta$pty == 4000
] <- 1

### Note: the nor_1933.csv row for the market towns of Akershus and Østfold puts
### a KrF seat there (giving 5 seats for a magnitude of 4). That seat is Lavik's
### Hordaland seat; KrF is not patched, so this does not affect the data.
