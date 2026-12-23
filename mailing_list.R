# =============================================================================
# MAILING LIST
# One row per single-family property with an ADU project or application, in the
# chosen communities, with its address written the way the Postal Service asks for
# (USPS Publication 28) and checked against a second source.
# Called by adu_permit_pipeline.Rmd. Reads only local files and sends nothing out.
#
# Two sources give an address for the same property:
#   Assessor   the parcel's address on the 2026 roll, joined on the APN
#   LADBS      the address and ZIP code on the property's ADU permits
# =============================================================================
suppressPackageStartupMessages({ library(dplyr); library(readr); library(stringr); library(tidyr) })

# Standard street suffixes (Publication 28, Appendix C1), for the spellings in the two files
ML_SUFFIX <- c(STREET = "ST", STR = "ST", AVENUE = "AVE", AV = "AVE", DRIVE = "DR", BOULEVARD = "BLVD", BL = "BLVD", ROAD = "RD", PLACE = "PL", LANE = "LN", COURT = "CT", TERRACE = "TER",
               TERR = "TER", CIRCLE = "CIR", TRAIL = "TRL", TR = "TRL", HIGHWAY = "HWY", PARKWAY = "PKWY", SQUARE = "SQ", PLAZA = "PLZ", ALLEY = "ALY", WALK = "WALK", WY = "WAY", CV = "CV", GLEN = "GLN",
               CANYON = "CYN", HEIGHTS = "HTS", POINT = "PT", VIEW = "VW", CRESCENT = "CRES", GREEN = "GRN", GARDENS = "GDNS", MOTORWAY = "MTWY")
ML_SUFFIX_OK <- unique(c(unname(ML_SUFFIX), "ST", "AVE", "DR", "BLVD", "RD", "PL", "LN", "CT", "TER", "CIR", "TRL", "HWY", "PKWY", "WAY", "ROW", "LOOP", "PATH", "RUN", "MALL"))
ML_DIR <- c(NORTH = "N", SOUTH = "S", EAST = "E", WEST = "W", N = "N", S = "S", E = "E", W = "W")
# City name the Postal Service prefers for each ZIP code; the Assessor prints LOS ANGELES for nearly every parcel in the City
ML_CITY <- c("91331" = "PACOIMA", "91340" = "SAN FERNANDO", "91342" = "SYLMAR", "91343" = "NORTH HILLS", "91345" = "MISSION HILLS", "91352" = "SUN VALLEY", "91402" = "PANORAMA CITY",
             "91040" = "SUNLAND", "91042" = "TUJUNGA", "91205" = "GLENDALE", "91204" = "GLENDALE", "91801" = "ALHAMBRA", "91030" = "SOUTH PASADENA", "91105" = "PASADENA", "90247" = "GARDENA")
ml_city <- function(zip) unname(ifelse(zip %in% names(ML_CITY), ML_CITY[zip], ifelse(str_detect(zip, "^900"), "LOS ANGELES", "")))

ml_clean <- function(x) str_squish(str_replace_all(str_to_upper(coalesce(x, "")), "[^A-Z0-9/# -]", " "))
ml_street <- function(x) {                       # "MAIN STREET" -> "MAIN ST"; a direction written after the suffix stays there
  x <- str_replace(ml_clean(x), "^0+(?=\\d+(ST|ND|RD|TH)\\b)", "")
  w <- str_split(x, " "); vapply(w, function(v) {
    if (length(v) > 2 && !grepl("^AVENUE$", v[1])) { e <- which(v %in% ML_SUFFIX_OK & seq_along(v) > 1); if (length(e) && max(e) < length(v) && grepl("^[0-9#]|/", v[max(e) + 1])) v <- v[seq_len(max(e))] }   # "37TH ST 1/4-1/2" -> "37TH ST"
    n <- length(v); if (n < 2 || (n == 2 && v[1] == "AVENUE")) return(paste(v, collapse = " "))
    k <- if (v[n] %in% names(ML_DIR) && n > 2 && (v[n - 1] %in% c(names(ML_SUFFIX), ML_SUFFIX_OK))) n - 1 else n
    if (v[k] %in% names(ML_SUFFIX)) v[k] <- ML_SUFFIX[[v[k]]]
    if (k < n) v[n] <- ML_DIR[[v[n]]]
    paste(v, collapse = " ") }, "")
}
ml_has_suffix <- function(st) str_detect(st, paste0(" (", paste(ML_SUFFIX_OK, collapse = "|"), ")( [NSEW])?$")) | str_detect(st, "^AVENUE \\d+")
ml_core <- function(st) {                        # street name without suffix, direction or spaces, to compare the two sources
  st <- str_remove(st, " (N|S|E|W)$"); st <- ifelse(ml_has_suffix(st) & str_count(st, " ") > 0, str_remove(st, " [A-Z]+$"), st)
  st <- str_replace_all(str_replace_all(st, "\\bSAINT\\b|\\bST\\b", "ST"), "\\bMOUNT\\b", "MT"); str_remove_all(st, "[^A-Z0-9]")
}
ml_parse <- function(a) {                        # an LADBS address, "1234 1/2 N MAIN ST UNIT 2"
  a <- str_remove(ml_clean(a), " N/A$"); a <- str_replace(str_replace(a, "\\bNORT$", "NORTH"), "\\bSOUT$", "SOUTH")     # LADBS cuts long street names
  m <- str_match(a, "^(\\d+)(?: (\\d/\\d))?(?: ?- ?(\\d+(?!/))?(?: ?(\\d/\\d))?)?(?: (N|S|E|W|NORTH|SOUTH|EAST|WEST)(?= \\S))? (.+)$")   # may be a range, "4920-4920 1/2 E MAIN ST"
  rest <- str_replace(m[, 7], "^(NORTH|SOUTH|EAST|WEST) (?=\\S+ (ST|AVE|DR|BLVD|RD|PL|WAY)$)", ""); u <- str_match(rest, "^(.*?)\\s+(?:#|UNIT|APT|STE|SUITE|BLDG|REAR|FRONT)\\s*(\\S*)$"); has_u <- !is.na(u[, 1])     # "N NORTH MAYWOOD AVE"
  tibble(p_num = m[, 2], p_frac = coalesce(m[, 3], ""), p_num2 = ifelse(coalesce(m[, 5], "") != "" & is.na(m[, 4]), m[, 2], coalesce(m[, 4], "")), p_frac2 = coalesce(m[, 5], ""), p_dir = coalesce(unname(ML_DIR[m[, 6]]), ""), p_street = ml_street(ifelse(has_u, u[, 2], rest)), p_unit = coalesce(ifelse(has_u, u[, 3], ""), ""))
}

# Assessor addresses, for every parcel in the chosen communities (their neighbors are used to check ZIP codes and street directions)
ml_read_assessor <- function(path_cache, path_roll, ains) {
  if (file.exists(path_cache)) { x <- read_csv(path_cache, col_types = cols(.default = "c"), na = character()); if (all(ains %in% x$ain)) return(x) }
  hdr <- names(read_csv(path_roll, n_max = 0, col_types = cols(.default = "c"), name_repair = "minimal"))
  want <- c("AIN", "Address House Number", "Address House Number Fraction", "Direction", "Street", "Unit Number", "City"); pos <- match(want, hdr); zip <- max(which(hdr == "Zip Code"))
  if (anyNA(pos)) stop("The Assessor roll has no column named: ", paste(want[is.na(pos)], collapse = ", "))
  x <- read_csv(path_roll, col_select = all_of(c(pos, zip)), col_types = cols(.default = "c"), name_repair = "minimal", progress = FALSE)
  names(x) <- c("ain", "num", "frac", "dir", "street", "unit", "city", "zip9")[order(order(c(pos, zip)))]
  x <- x %>% mutate(across(everything(), ~ str_trim(coalesce(.x, "")))) %>% filter(ain %in% ains) %>% distinct(ain, .keep_all = TRUE)
  x <- bind_rows(x, tibble(ain = setdiff(ains, x$ain), num = "", frac = "", dir = "", street = "", unit = "", city = "", zip9 = ""))      # parcels not on the roll
  dir.create(dirname(path_cache), showWarnings = FALSE, recursive = TRUE); write_csv(x, path_cache); x
}
# Addresses on the permits themselves
ml_read_permits <- function(path_cache, paths, roots, parse_root) {
  if (file.exists(path_cache)) { x <- read_csv(path_cache, col_types = cols(.default = "c"), na = character()); if (all(roots %in% x$asked)) return(filter(x, address != "")) }
  x <- bind_rows(lapply(paths, function(p) read_csv(p, col_select = c("PERMIT_NBR", "PRIMARY_ADDRESS", "ZIP_CODE"), col_types = cols(.default = "c"), progress = FALSE) %>%
    mutate(root = parse_root(PERMIT_NBR)) %>% filter(root %in% roots))) %>%
    transmute(asked = root, permit = PERMIT_NBR, address = ml_clean(PRIMARY_ADDRESS), zip = str_sub(coalesce(ZIP_CODE, ""), 1, 5)) %>% distinct()
  x <- bind_rows(x, tibble(asked = setdiff(roots, x$asked), permit = "", address = "", zip = ""))
  dir.create(dirname(path_cache), showWarnings = FALSE, recursive = TRUE); write_csv(x, path_cache); filter(x, address != "")
}

# Parcels near each property (within about 500 ft): the ZIP code most of them have, and whether the street on the permit runs there
ml_near <- function(asr, want) {                 # want: ain, p_core (street on the permit), own_core (street on the roll)
  g <- asr %>% filter(!is.na(pt_x)) %>% transmute(ain, a_core, a_zip, gx = pt_x %/% 500, gy = pt_y %/% 500)
  around <- tidyr::crossing(dx = -1:1, dy = -1:1)
  n <- want %>% select(ain) %>% inner_join(select(g, ain, gx, gy), by = "ain") %>% tidyr::crossing(around) %>% mutate(gx = gx + dx, gy = gy + dy) %>%
    inner_join(rename(g, near = ain), by = c("gx", "gy"), relationship = "many-to-many") %>% filter(near != ain)
  z <- n %>% filter(a_zip != "") %>% count(ain, a_zip) %>% group_by(ain) %>% summarise(near_zip = a_zip[which.max(n)], near_share = max(n) / sum(n), near_n = sum(n), .groups = "drop")
  w <- want %>% filter(p_core != "", p_core != own_core) %>% inner_join(select(g, ain, gx, gy), by = "ain") %>% tidyr::crossing(tidyr::crossing(dx = -3:3, dy = -3:3)) %>% mutate(gx = gx + dx, gy = gy + dy) %>%
    semi_join(g, by = c("gx", "gy", "p_core" = "a_core")) %>% distinct(ain) %>% mutate(street_near = TRUE)       # corner blocks can be long, so the side street is looked for within about 1,500 ft
  full_join(z, w, by = "ain")
}

# rows: one row per project or application (root, status, units, source, adu_kind, adu_removed, prop_id, cpa)
# assessor: ain, num, frac, dir, street, unit, city, zip9, pt_x, pt_y for every parcel in the communities
build_mailing <- function(rows, assessor, permits) {
  # The Assessor address in postal form
  asr <- assessor %>% transmute(ain, pt_x, pt_y, a_num = ifelse(str_detect(num, "^0*[1-9]\\d*$"), str_remove(num, "^0+"), ""), a_frac = ifelse(str_detect(frac, "^\\d/\\d$"), frac, ""),
                                a_dir = coalesce(unname(ML_DIR[str_to_upper(dir)]), ""), a_street = ml_street(street), a_unit = str_remove(ml_clean(unit), "^(#|UNIT|APT) ?"),
                                a_zip = ifelse(str_detect(zip9, "^9\\d{4}"), str_sub(zip9, 1, 5), ""), a_plus4 = coalesce(str_match(zip9, "^\\d{5}-?(\\d{4})$")[, 2], "")) %>%
    mutate(a_plus4 = ifelse(a_plus4 == "0000", "", a_plus4), a_core = ml_core(a_street))
  streets <- asr %>% filter(a_num != "", a_core != "") %>% group_by(a_core) %>% summarise(dir_share = mean(a_dir != ""), suffix_share = mean(ml_has_suffix(a_street)), n_street = n(), .groups = "drop")
  pm <- permits %>% select(root = asked, address, zip) %>% distinct() %>% bind_cols(ml_parse(.$address)) %>% mutate(p_core = ml_core(p_street))
  props <- rows %>% filter(!is.na(prop_id)) %>% group_by(ain = prop_id, cpa) %>%
    summarise(units_completed = sum(units[status == "Completed"]), units_in_progress = sum(units[status == "In progress"]), units_not_live = sum(units[status == "Not live"]),
              status = c("Completed", "In progress", "Not live")[min(match(status, c("Completed", "In progress", "Not live")))],
              found_by = paste(unique(source[source != ""]), collapse = "; "), adu_type = paste(unique(adu_kind), collapse = "; "),
              dropped_or_removed = paste(unique(adu_removed[adu_removed != ""]), collapse = "; "), projects = paste(root[!startsWith(root, "ASR-")], collapse = "; "), .groups = "drop")
  stopifnot(!any(duplicated(props$ain)))
  # Of the addresses on the property's permits, the one closest to the Assessor's is compared with it
  pick <- rows %>% filter(!is.na(prop_id)) %>% select(ain = prop_id, root) %>% inner_join(pm, by = "root", relationship = "many-to-many") %>% filter(!is.na(p_num)) %>% left_join(select(asr, ain, a_num, a_core), by = "ain") %>%
    mutate(hit = 2L * (p_core == a_core & (p_num == a_num | p_num2 == a_num)) + (p_core == a_core)) %>% arrange(ain, desc(hit), p_frac != "", desc(root))
  best <- pick %>% distinct(ain, .keep_all = TRUE) %>% select(ain, p_zip = zip, p_num, p_frac, p_num2, p_frac2, p_dir, p_street, p_unit, p_core)
  # Every address on the permits that is not the Assessor's own: usually the number the City gave the ADU
  own <- function(num, frac, dir, st) str_squish(paste(num, frac, dir, st))
  adu <- bind_rows(pick %>% transmute(ain, a_num, a_core, p_core, num = p_num, frac = p_frac, dir = p_dir, st = p_street), pick %>% filter(p_num2 != "") %>% transmute(ain, a_num, a_core, p_core, num = p_num2, frac = p_frac2, dir = p_dir, st = p_street)) %>%
    filter(!(num == a_num & frac == "" & p_core == a_core)) %>% group_by(ain) %>% summarise(other_permit_addresses = paste(unique(own(num, frac, dir, st)), collapse = "; "), .groups = "drop")
  x <- props %>% left_join(asr, by = "ain") %>% left_join(best, by = "ain") %>% left_join(adu, by = "ain") %>% left_join(streets, by = "a_core")
  x <- x %>% left_join(ml_near(asr, transmute(x, ain, p_core = coalesce(p_core, ""), own_core = coalesce(a_core, ""))), by = "ain") %>%
    mutate(across(c(starts_with("a_"), p_zip, p_num, p_frac, p_num2, p_frac2, p_dir, p_street, p_unit, p_core, other_permit_addresses, near_zip), ~ coalesce(.x, "")), street_near = coalesce(street_near, FALSE),
           a_full = a_num != "" & a_street != "", p_full = p_num != "" & p_street != "", an = suppressWarnings(as.numeric(a_num)),
           same_street = a_full & p_full & a_core == p_core, same_num = same_street & (a_num == p_num | a_num == p_num2),
           near_num = same_street & (abs(an - suppressWarnings(as.numeric(p_num))) <= 20 | coalesce(abs(an - suppressWarnings(as.numeric(p_num2))) <= 20, FALSE)),
           corner = a_full & p_full & !same_street & street_near,       # the permit's street runs beside the property: a corner or through lot
           needs_dir = a_full & a_dir == "" & coalesce(dir_share, 0) >= 0.5,
           num = ifelse(a_full, a_num, p_num), frac = ifelse(a_full, a_frac, p_frac), unit = ifelse(a_full, a_unit, ""),
           dir = ifelse(a_full, ifelse(needs_dir & same_street, p_dir, a_dir), p_dir), street = ifelse(a_full, ifelse(!ml_has_suffix(a_street) & same_street & ml_has_suffix(p_street), p_street, a_street), p_street),
           zip_near = near_zip != "" & near_share >= 0.8 & near_n >= 10,
           zip = case_when(a_zip != "" & a_zip == p_zip ~ a_zip, a_zip != "" & zip_near & a_zip == near_zip ~ a_zip, p_zip != "" & zip_near & p_zip == near_zip ~ p_zip, a_zip != "" ~ a_zip, TRUE ~ p_zip),
           zip_ok = zip != "" & ((a_zip == p_zip) | (zip_near & zip == near_zip)), plus4 = ifelse(zip == a_zip & a_full, a_plus4, ""), city = ml_city(zip),
           no_suffix = street != "" & !ml_has_suffix(street) & coalesce(suffix_share, 0) > 0,      # the same street carries a suffix elsewhere
           delivery = str_squish(paste(num, frac, dir, street, ifelse(unit == "", "", ifelse(unit %in% c("REAR", "FRNT", "UPPR", "LOWR"), unit, paste("UNIT", unit))))),
           source = case_when(same_num ~ "Assessor and permit give the same address", near_num ~ "Same street; the permit gives a number beside it", corner ~ "Corner lot; the permit gives the side street",
                              a_full & p_full ~ "The two sources differ", a_full ~ "Assessor only", p_full ~ "Permit only", TRUE ~ "None"))
  x <- x %>% left_join(x %>% filter(delivery != "") %>% count(delivery, zip, name = "n_same"), by = c("delivery", "zip")) %>% mutate(
    to_fix = str_remove(paste0(
      ifelse(num == "" | street == "", "; no street address in either source", ""), ifelse(zip == "", "; no ZIP code", ""), ifelse(zip != "" & city == "", "; ZIP code belongs to another area", ""),
      ifelse(zip != "" & city != "" & !zip_ok, "; ZIP code not confirmed", ""), ifelse(no_suffix, "; street is missing its suffix (ST, AVE)", ""), ifelse(needs_dir & dir == "", "; street needs a direction (N, S, E, W)", ""),
      ifelse(source == "The two sources differ" & !same_street, "; the permit names another street", ""), ifelse(source == "The two sources differ" & same_street, "; the permit gives a distant house number", ""),
      ifelse(source == "Permit only", "; the Assessor has no address", ""), ifelse(coalesce(n_same, 1L) > 1, "; same address on more than one parcel", "")), "^; "),
    check = case_when(to_fix != "" ~ "Check by hand", source == "Assessor only" ~ "Ready, one source", TRUE ~ "Ready"))
  x %>% transmute(community = cpa, apn = ain, apn_formatted = paste(str_sub(ain, 1, 4), str_sub(ain, 5, 7), str_sub(ain, 8, 10), sep = "-"), status, units_completed, units_in_progress, units_not_live, adu_type, dropped_or_removed, found_by,
                  address = delivery, city, state = ifelse(delivery == "", "", "CA"), zip, zip4 = plus4, address_check = check, to_fix, address_basis = source, other_permit_addresses, projects,
                  s_ = str_squish(paste(street, dir)), n_ = suppressWarnings(as.numeric(num))) %>% arrange(community, zip, s_, n_) %>% select(-s_, -n_)
}
