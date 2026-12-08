### Norway (October 1949)

### Data from https://en.wikipedia.org/wiki/1949_Norwegian_parliamentary_election

patch <- readr::read_csv(here::here("_data",
                                    "man",
                                    "nor_1949.csv"),
                         show_col_types = FALSE) |>
    dplyr::rename_with(trimws)

### Table contains information on seats won by
### Ap / Det norske Arbeiderparti (5)
### H / Høyre (12)
### V / Venstre (25)
### B / Bondepartiet (3)
### KrF / Kristelig Folkeparti (13)

### Patch magnitudes first
patch_mags <- patch[, c("cst", "mag")]
### Use CLEA election id
patch_mags$id <- 538

if (anyDuplicated(patch_mags[, c("cst")])) {
    stop("Duplicate entries in patches for Norway 1949")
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
parties <- c("Ap", "H", "V", "B", "KrF")


patch <- patch |>
    dplyr::mutate(across(all_of(parties), \(x) coalesce(x, 0L))) |>
    dplyr::select(cst, all_of(parties)) |>
    tidyr::pivot_longer(cols = all_of(parties),
                        values_to = "seat") |>
    dplyr::mutate(pty = case_when(
                      name == "Ap" ~ 5,
                      name == "H" ~ 12,
                      name == "V" ~ 25,
                      name == "B" ~ 3,
                      name == "KrF" ~ 13,
                      )) |>
    dplyr::select(cst, pty, seat) |>
    dplyr::group_by(cst, pty) |>
    dplyr::summarize(seat = sum(seat), .groups = "drop") |>
    dplyr::mutate(id = 538)

dta <- dta |>
    dplyr::left_join(patch,
              by = join_by(id, cst, pty),
              suffix = c("", ".patch"),
              relationship = "one-to-one") |>
    dplyr::mutate(seat = case_when((is.na(seat) | seat == -990) ~ seat.patch,
                            TRUE ~ seat)) |>
    dplyr::select(-seat.patch)

rm(patch)


### Seats won by joint lists ------------------------------------------------
###
### After the patch above, CLEA sums to 141 of 150 seats. The nine missing seats
### were won by bourgeois joint lists (felleslister), which have their own rows
### in CLEA (pty 5001-5004). The patch file attributes these seats to member
### parties, which have no separate row in those constituencies, so the seats
### were dropped. Per https://no.wikipedia.org/wiki/Stortingsvalget_1949 and
### https://no.wikipedia.org/wiki/Liste_over_stortingsrepresentanter_1950%E2%80%931953 :
###
### Buskerud (4),   B/V   (5004): 1 seat (Hans Evju, B)
### Hedmark (15),   H/B/V (5002): 2 seats (Einar Frogner, B; Alv Kjøs, H)
### Østfold (21),   H/B/V (5002): 2 seats (Wilhelm Bredal, B; Sverre Gjørwad, H)
### Rogaland (23),  H/B   (5001): 1 seat (Elisæus Vatnaland, B)
### Telemark (26),  H/B   (5001): 1 seat (Halvor Bunkholt, B)
### Vest-Agder (28),H/B   (5001): 1 seat (Gabriel Moseid, B)
### Vestfold (29),  B/V   (5004): 1 seat (Karl Edvardsen, V)
###
### (nor_1949.csv, copied from English Wikipedia, attributes some of these
### joint-list seats to the wrong member party, e.g. Vestfold to B rather than
### V. This does not affect the data because those parties have no rows there.)

joint_seats <- tibble::tribble(
  ~cst, ~pty, ~joint_seat,
     4, 5004, 1,
    15, 5002, 2,
    21, 5002, 2,
    23, 5001, 1,
    26, 5001, 1,
    28, 5001, 1,
    29, 5004, 1
) |>
  dplyr::mutate(id = 538)

dta <- dta |>
  dplyr::left_join(joint_seats, by = c("id", "cst", "pty")) |>
  dplyr::mutate(seat = dplyr::coalesce(joint_seat, seat)) |>
  dplyr::select(-joint_seat)

rm(joint_seats)
