### Norway (October 1936)

### Data from https://en.wikipedia.org/wiki/1936_Norwegian_parliamentary_election

patch <- readr::read_csv(here::here("_data",
                                    "man",
                                    "nor_1936.csv"),
                         show_col_types = FALSE) |>
    dplyr::rename_with(trimws)

### Table contains information on seats won by
### Ap / Det norske Arbeiderparti (5)
### H-Fv / Høyre og Frisinnede Venstre (12)
### V / Venstre (25)
### B / Bondepartiet (3)
### SfP / Samfundspartiet (20)
###
### The data file also records two seats for Kristelig Folkeparti (KrF) in
### Hordaland. CLEA has no party code for KrF in 1936, so these seats cannot
### be patched onto an existing row and are omitted here. (The patch template
### only updates existing CLEA rows; it does not add new ones.)

### Patch magnitudes first
patch_mags <- patch[, c("cst", "mag")]
### Use CLEA election id
patch_mags$id <- 536

if (anyDuplicated(patch_mags[, c("cst")])) {
    stop("Duplicate entries in patches for Norway 1936")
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
parties <- c("Ap", "H-Fv", "V", "B", "SfP")


patch <- patch |>
    dplyr::mutate(across(all_of(parties), \(x) coalesce(x, 0L))) |>
    dplyr::select(cst, all_of(parties)) |>
    tidyr::pivot_longer(cols = all_of(parties),
                        values_to = "seat") |>
    dplyr::mutate(pty = case_when(
                      name == "Ap" ~ 5,
                      name == "H-Fv" ~ 12,
                      name == "V" ~ 25,
                      name == "B" ~ 3,
                      name == "SfP" ~ 20,
                      )) |>
    dplyr::select(cst, pty, seat) |>
    dplyr::group_by(cst, pty) |>
    dplyr::summarize(seat = sum(seat), .groups = "drop") |>
    dplyr::mutate(id = 536)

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
### After the patch above, Hordaland (cst 16) has 6 of 8 seats. The two missing
### seats were won by Kristelig Folkeparti (Nils Lavik and Hans Svarstad), whose
### votes are in the "others" row; CLEA has no KrF row in 1936.
### https://no.wikipedia.org/wiki/Liste_over_stortingsrepresentanter_1937%E2%80%931945
### https://no.wikipedia.org/wiki/Stortingsvalget_1936 ("fikk inn to
### representanter fra Hordaland")

dta$seat[
  dta$id == 536 &
    dta$cst == 16 &
    dta$pty == 4000
] <- 2
