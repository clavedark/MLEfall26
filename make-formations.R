# make-formations.R ------------------------------------------------------------
#
# Builds data/formations.csv: government formation as a choice among coalitions.
# One row per post-election government formation per potential coalition -- every
# combination of the parties in parliament -- with an indicator for the coalition
# that actually formed and the coalition attributes in Martin and Stevenson
# (2001, AJPS). Running data for the conditional logit in the Choice I deck.
#
# Source: ParlGov 2024 release (Döring & Manow), Harvard Dataverse,
# doi:10.7910/DVN/2VZ5ZC, CC0 1.0, via the files make-cabinets.R caches in
# data/parlgov-raw/, and data/cabinets.csv itself. Run make-cabinets.R first.
#
# CODING RULES -----------------------------------------------------------------
#
# Formations  The first non-caretaker cabinet after each parliamentary election
#             (cabinets.csv: postelection == 1), outside Central and Eastern
#             Europe (cee == 0).
# Parties     Parties holding at least 2% of the seats. Smaller parties are
#             left out of the choice set, which keeps it to a manageable size.
#             Formations whose actual cabinet includes a party below 2% are
#             dropped, since the coalition that formed would not be in the
#             choice set. So are formations where any party at 2% or more has
#             no ParlGov left-right position.
# Coalitions  Every nonempty combination of those parties. With p parties
#             there are 2^p - 1 of them.
# chosen      1 for the coalition whose parties are exactly the cabinet's
#             parties, 0 otherwise. One per formation.
#
# Coalition attributes
#   parties    number of parties in the coalition
#   seatshare  coalition's seats over all seats in parliament
#   majority   seatshare > 0.5
#   minwin     minimal winning: a majority that loses it if any one party leaves
#   range      left-right distance between the coalition's most extreme parties
#              (ParlGov 0-10 scale; 0 for one-party coalitions)
#   largest    includes the party with the most seats
#   median     includes the median party on the left-right scale: the party
#              holding the seat at which half the seats are to its left and half
#              to its right, counting every party in parliament with a position
#   incumbent  the same parties as the cabinet in office before the election
#
# Packages: tidyverse, here -- both in the project library.

library(tidyverse)
library(here)

raw_dir <- here::here("data", "parlgov-raw")

cabs <- read_csv(here::here("data", "cabinets.csv"), show_col_types = FALSE)
pv   <- read_csv(file.path(raw_dir, "view_cabinet.csv"), show_col_types = FALSE)

formations <- cabs %>%
  filter(postelection == 1, cee == 0) %>%
  select(cabinet_id, country, cabinet_name, start_date)

# the party set of every cabinet, for the incumbent coalition
cabinet_sets <- pv %>%
  filter(cabinet_party == 1) %>%
  group_by(cabinet_id) %>%
  summarise(set = paste(sort(party_id), collapse = "-"), .groups = "drop")

previous <- pv %>%
  distinct(cabinet_id, previous_cabinet_id) %>%
  left_join(cabinet_sets, by = c("previous_cabinet_id" = "cabinet_id")) %>%
  select(cabinet_id, previous_set = set)

# every party with seats in each formation's parliament
parl <- pv %>%
  filter(cabinet_id %in% formations$cabinet_id, seats > 0) %>%
  group_by(cabinet_id) %>%
  mutate(total = coalesce(first(election_seats_total), sum(seats)),
         share = seats / total) %>%
  ungroup()

# largest and median party, from every party in parliament
pivotal <- parl %>%
  group_by(cabinet_id) %>%
  summarise(largest_id = party_id[which.max(seats)],
            median_id  = {
              d <- tibble(party_id, seats, left_right) %>%
                filter(!is.na(left_right)) %>%
                arrange(left_right)
              d$party_id[which(cumsum(d$seats) >= sum(d$seats) / 2)[1]]
            },
            .groups = "drop")

# the choice set: parties at 2% or more, with the drop rules above
choice_parties <- parl %>%
  group_by(cabinet_id) %>%
  filter(!any(cabinet_party == 1 & share < 0.02)) %>%
  filter(share >= 0.02) %>%
  filter(!any(is.na(left_right))) %>%
  ungroup()

# all coalitions of one formation's parties, with their attributes
enumerate <- function(d, largest_id, median_id, previous_set) {
  p <- nrow(d)
  actual <- paste(sort(d$party_id[d$cabinet_party == 1]), collapse = "-")
  map_dfr(1:(2^p - 1), function(m) {
    member <- bitwAnd(m, 2^(0:(p - 1))) > 0
    s <- sum(d$share[member])
    set <- paste(sort(d$party_id[member]), collapse = "-")
    tibble(coalition = paste(d$party_name_short[member][order(d$left_right[member])],
                             collapse = "+"),
           chosen    = as.numeric(set == actual),
           parties   = sum(member),
           seatshare = s,
           majority  = as.numeric(s > 0.5),
           minwin    = as.numeric(s > 0.5 && all(s - d$share[member] <= 0.5)),
           range     = diff(range(d$left_right[member])),
           largest   = as.numeric(largest_id %in% d$party_id[member]),
           median    = as.numeric(median_id %in% d$party_id[member]),
           incumbent = as.numeric(!is.na(previous_set) && set == previous_set))
  })
}

coalitions <- choice_parties %>%
  left_join(pivotal, by = "cabinet_id") %>%
  left_join(previous, by = "cabinet_id") %>%
  group_by(cabinet_id) %>%
  group_modify(~ enumerate(.x, .x$largest_id[1], .x$median_id[1], .x$previous_set[1])) %>%
  ungroup()

# every formation should have exactly one chosen coalition
stopifnot(all(tapply(coalitions$chosen, coalitions$cabinet_id, sum) == 1))

out <- formations %>%
  inner_join(coalitions, by = "cabinet_id") %>%
  mutate(year = as.integer(format(as.Date(start_date), "%Y")),
         across(c(seatshare, range), ~ round(.x, 4))) %>%
  select(formation = cabinet_id, country, year, cabinet_name, coalition, chosen,
         parties, seatshare, majority, minwin, range, largest, median, incumbent) %>%
  arrange(country, year, formation, desc(chosen), parties)

write_csv(out, here::here("data", "formations.csv"))

cat(n_distinct(out$formation), "formations in", n_distinct(out$country), "countries,",
    nrow(out), "potential coalitions\n")
