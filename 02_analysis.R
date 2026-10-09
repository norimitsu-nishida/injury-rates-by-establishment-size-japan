library(tidyverse)
library(readxl)
library(jsonlite)

# Fatal and reported occupational injury rates by establishment size in Japan, 2009-2025: an ecological study of national statistics
# Builds the panels output/panel_all.csv and output/panel_industry.csv from data/ and prints Tables 1 and 2 and Appendix Table A2. Run from this folder.
# The main analysis removes construction, whose size in the numerator is the crew at the work site.

DATA <- "data"
dir.create("output", showWarnings = FALSE)

BINS      <- c("1-9", "10-29", "30-49", "50-99", "100-299", "300+")
YEARS     <- 2009:2025
BENCHMARK <- c(2009, 2012, 2014, 2016, 2021, 2024)

## Numerator-----
# NOTE: worksheet 5 (業種・規模). Column 1 is the label, columns 2-7 the six size classes.
read_kakutei <- function(file){
  path  <- file.path(DATA, file)
  sheet <- grep("規模", excel_sheets(path), value = TRUE)[1]
  raw   <- read_excel(path, sheet = sheet, col_names = FALSE, col_types = "text", .name_repair = "minimal")
  tibble(label = raw[[1]] |> replace_na("") |> str_remove("^[0-9]+[[:space:]]+") |> str_squish()) |>
    bind_cols(raw[, 2:7] |> set_names(BINS) |> mutate(across(everything(), ~ suppressWarnings(as.numeric(.x)))))
}

# NOTE: a label can appear at several levels; the last row is the one wanted
pickrow <- function(d, label){
  hit <- which(d$label == label)
  if (length(hit) == 0) return(rep(0, length(BINS)))
  as.numeric(d[max(hit), BINS]) |> replace_na(0)
}

# NOTE: public administration is subtracted, because the Economic Census covers private establishments only.
# 建設業小計 is construction in the accident statistics' own industry classification.
counts <- function(kind, year, suffix = ""){
  d <- read_kakutei(sprintf("%s_%d%s.%s", kind, year, suffix,
                            if (suffix != "" || year >= 2022) "xlsx" else "xls"))
  tibble(year = year, bin = BINS, kind = kind,
         n   = pickrow(d, "合計") - pickrow(d, "官公署"),
         con = pickrow(d, "建設業小計"))
}

num <- map_dfr(YEARS, function(y) bind_rows(counts("death", y), counts("injury", y)))
numex <- map_dfr(c(2020, 2021), function(y) bind_rows(counts("death", y, "_excovid"), counts("injury", y, "_excovid")))

# NOTE: the published counts include occupational COVID-19 in 2020 and 2021; the main series removes it
num <- num |>
  left_join(numex, by = c("year", "bin", "kind"), suffix = c("_pub", "")) |>
  mutate(n = coalesce(n, n_pub), con = coalesce(con, con_pub)) |>
  pivot_wider(names_from = kind, values_from = c(n, n_pub, con, con_pub)) |>
  rename(death = n_death, injury = n_injury, death_pub = n_pub_death, injury_pub = n_pub_injury,
         death_con = con_death, injury_con = con_injury, death_con_pub = con_pub_death, injury_con_pub = con_pub_injury)

num |> summarise(across(death:injury_con, sum))

## Denominator-----
tables <- read_csv(file.path(DATA, "estat_tables.csv"), col_types = cols(.default = "c")) |>
  mutate(year = as.integer(year))

# NOTE: census size class -> the six classes. 総数, 0人 and the single-worker classes drop out.
classtobin <- tribble(
  ~class,        ~bin,
  "1～4人",      "1-9",
  "5～9人",      "1-9",
  "10～19人",    "10-29",
  "20～29人",    "10-29",
  "30～49人",    "30-49",
  "50～99人",    "50-99",
  "100～199人",  "100-299",
  "200～299人",  "100-299",
  "300～499人",  "300+",
  "500～999人",  "300+",
  "1000人以上",  "300+",
  "1,000人以上", "300+",
  "300人以上",   "300+"
)

classes <- function(id, axis){
  m  <- fromJSON(file.path(DATA, sprintf("meta_%s.json", id)), simplifyVector = FALSE)
  ax <- keep(m$GET_META_INFO$METADATA_INF$CLASS_INF$CLASS_OBJ, ~ .x[["@id"]] == axis)[[1]]$CLASS
  if (!is.null(ax[["@code"]])) ax <- list(ax)
  tibble(code = map_chr(ax, "@code"), name = map_chr(ax, "@name"))
}

# NOTE: one census table by size class. The industry axis holds all industries, divisions and finer groups
# side by side, so one code is kept: all industries (the largest total) or JSIC division D construction.
census <- function(tag, year, industry = "all"){
  spec <- tables |> filter(tag == !!tag, year == !!year)
  size <- paste0("@", spec$sizecol)

  v <- read_rds(file.path(DATA, sprintf("estat_%s_%d.rds", tag, year))) |>
    mutate(val = suppressWarnings(as.numeric(`$`))) |>
    filter(!is.na(val)) |>
    inner_join(classes(spec$id, spec$sizecol) |> inner_join(classtobin, by = c("name" = "class")) |> select(code, bin),
               by = setNames("code", size))

  catcols <- setdiff(grep("^@cat", names(v), value = TRUE), size)
  indcol  <- catcols[which.max(map_int(catcols, ~ n_distinct(v[[.x]])))]
  keep    <- if (industry == "all") {
    v |> summarise(total = sum(val), .by = all_of(indcol)) |> slice_max(total) |> pull(1)
  } else {
    classes(spec$id, str_remove(indcol, "^@")) |> filter(str_detect(name, "^(D[[:space:]]*)?建設業$")) |> pull(code)
  }
  stopifnot(length(keep) == 1)

  v |>
    filter(.data[[indcol]] == keep) |>
    summarise(value = sum(val), .by = bin) |>
    mutate(year = year)
}

reg <- map_dfr(BENCHMARK, ~ census("reg", .x))
eng <- map_dfr(BENCHMARK, ~ census("eng", .x))
est <- map_dfr(BENCHMARK, ~ census("est", .x))
con     <- map_dfr(BENCHMARK, ~ census("reg", .x, "construction"))
eng_con <- map_dfr(BENCHMARK, ~ census("eng", .x, "construction"))
est_con <- map_dfr(BENCHMARK, ~ census("est", .x, "construction"))

# NOTE: without construction, JSIC division D is subtracted before interpolation. Subtracting the division keeps the
# establishments whose industry is undetermined below it (格付不能).
nocon     <- reg |> left_join(con,     by = c("bin", "year"), suffix = c("", "_con")) |> mutate(value = value - value_con)
eng_nocon <- eng |> left_join(eng_con, by = c("bin", "year"), suffix = c("", "_con")) |> mutate(value = value - value_con)
est_nocon <- est |> left_join(est_con, by = c("bin", "year"), suffix = c("", "_con")) |> mutate(value = value - value_con)

# NOTE: log-linear interpolation between benchmark years; 2025 holds the 2024 value (rule = 2). A cell with a census
# count of zero (livestock and fisheries at 300 or more in 2016) is interpolated linearly instead.
interpolate <- function(d){
  map_dfr(BINS, function(b){
    x <- d |> filter(bin == b) |> arrange(year)
    py <- if (all(x$value > 0)) exp(approx(x$year, log(x$value), xout = YEARS, rule = 2)$y)
          else approx(x$year, x$value, xout = YEARS, rule = 2)$y
    tibble(bin = b, year = YEARS, py = py)
  })
}

## Panel-----
# NOTE: all = all industries. Every count and employee-year column with construction included.
all <- interpolate(reg) |>
  left_join(interpolate(eng)       |> rename(eng = py),       by = c("bin", "year")) |>
  left_join(interpolate(nocon)     |> rename(py_nocon = py),  by = c("bin", "year")) |>
  left_join(interpolate(eng_nocon) |> rename(eng_nocon = py), by = c("bin", "year")) |>
  left_join(num, by = c("bin", "year")) |>
  mutate(bin = factor(bin, BINS)) |>
  arrange(year, bin)

stopifnot(nrow(all) == 102, !anyNA(all))

# NOTE: *_published include occupational COVID-19 in 2020 and 2021
all |>
  transmute(year, size = bin, deaths = death, reported_injuries = injury,
            deaths_published = death_pub, reported_injuries_published = injury_pub,
            regular_employee_years = round(py), persons_engaged_years = round(eng),
            deaths_construction = death_con, reported_injuries_construction = injury_con,
            deaths_construction_published = death_con_pub, reported_injuries_construction_published = injury_con_pub,
            regular_employee_years_excl_construction = round(py_nocon),
            persons_engaged_years_excl_construction = round(eng_nocon)) |>
  write_excel_csv("output/panel_all.csv")

# NOTE: dat = the main analysis, construction removed from the numerator and the denominator
dat <- all |>
  mutate(death = death - death_con, injury = injury - injury_con,
         death_pub = death_pub - death_con_pub, injury_pub = injury_pub - injury_con_pub,
         py = py_nocon, eng = eng_nocon)

# NOTE: construction alone. Its employee-years are the difference between all industries and the rest.
cons <- all |> mutate(death = death_con, injury = injury_con, py = py - py_nocon)

## Industry groups-----
# NOTE: eleven groups of the accident statistics' industry classification. Finance and advertising, film and theatre,
# communications, education and research, cleaning and slaughtering and other are merged, because JSIC major groups
# 39, 41, 72 and 74 straddle them.
groupcounts <- function(kind, year, suffix = ""){
  d <- read_kakutei(sprintf("%s_%d%s.%s", kind, year, suffix,
                            if (suffix != "" || year >= 2022) "xlsx" else "xls"))
  tibble(year = year, bin = BINS, kind = kind,
         `農林業`       = pickrow(d, "農林業小計"),
         `畜産・水産業` = pickrow(d, "畜産･水産業小計"),
         `鉱業`         = pickrow(d, "鉱業小計"),
         `建設業`       = pickrow(d, "建設業小計"),
         `製造業`       = pickrow(d, "製造業小計"),
         `運輸交通業`   = pickrow(d, "運輸交通業小計"),
         `貨物取扱業`   = pickrow(d, "貨物取扱小計"),
         `商業`         = pickrow(d, "商業"),
         `保健衛生`     = pickrow(d, "保健衛生業"),
         `接客娯楽`     = pickrow(d, "接客娯楽"),
         `その他`       = pickrow(d, "金融広告業") + pickrow(d, "映画・演劇業") + pickrow(d, "通信業") +
                          pickrow(d, "教育研究") + pickrow(d, "清掃・と畜") + pickrow(d, "その他の事業")) |>
    pivot_longer(!c(year, bin, kind), names_to = "grp", values_to = "n")
}

numind <- map_dfr(YEARS, function(y) bind_rows(groupcounts("death", y), groupcounts("injury", y)))
numindex <- map_dfr(c(2020, 2021), function(y) bind_rows(groupcounts("death", y, "_excovid"), groupcounts("injury", y, "_excovid")))
numind <- numind |>
  left_join(numindex, by = c("year", "bin", "kind", "grp"), suffix = c("_pub", "")) |>
  mutate(n = coalesce(n, n_pub)) |>
  pivot_wider(names_from = kind, values_from = c(n, n_pub)) |>
  rename(death = n_death, injury = n_injury, death_pub = n_pub_death, injury_pub = n_pub_injury)

# NOTE: the eleven groups sum to all industries minus public administration, and the construction group is 建設業小計
numind |> summarise(death = sum(death), injury = sum(injury), .by = c(year, bin)) |>
  left_join(num, by = c("year", "bin"), suffix = c("", "_all")) |>
  filter(death != death_all | injury != injury_all)
# FOOTNOTE: zero rows
stopifnot(all.equal(numind |> filter(grp == "建設業") |> arrange(year, match(bin, BINS)) |> pull(death),
                    num |> arrange(year, match(bin, BINS)) |> pull(death_con)))

# NOTE: the groups as ranges of JSIC major groups 01-96, following the official correspondence between the accident
# classification and JSIC (業種区分一覧表) [horei2015]. Electricity, gas and water (33-36) and vehicle and machine
# repair (89-90) are manufacturing; warehousing (47), real estate and goods rental (69-70) and take-out and delivery
# meals (77) are commerce; postal services (49, 86) are communications.
GRPMAP <- tribble(
  ~grp,           ~from, ~to,
  "農林業",           1,   2,
  "畜産・水産業",     3,   4,
  "鉱業",             5,   5,
  "建設業",           6,   8,
  "製造業",           9,  36,
  "その他",          37,  41,
  "運輸交通業",      42,  46,
  "商業",            47,  47,
  "運輸交通業",      48,  48,
  "その他",          49,  49,
  "商業",            50,  61,
  "その他",          62,  68,
  "商業",            69,  70,
  "その他",          71,  74,
  "接客娯楽",        75,  76,
  "商業",            77,  78,
  "その他",          79,  79,
  "接客娯楽",        80,  80,
  "その他",          81,  82,
  "保健衛生",        83,  85,
  "その他",          86,  88,
  "製造業",          89,  90,
  "その他",          91,  96
)

# NOTE: JSIC minor groups that the correspondence places in another group than their major group. A minor group split
# across groups by its detailed groups goes where most of its 2016 regular employees are.
SUBMOVE <- tribble(
  ~minor, ~from,        ~to,
  "012",  "農林業",     "畜産・水産業",
  "413",  "その他",     "商業",
  "414",  "その他",     "商業",
  "444",  "運輸交通業", "貨物取扱業",
  "481",  "運輸交通業", "貨物取扱業",
  "482",  "運輸交通業", "貨物取扱業",
  "483",  "運輸交通業", "貨物取扱業",
  "484",  "運輸交通業", "製造業",
  "489",  "運輸交通業", "その他",
  "681",  "その他",     "商業",
  "781",  "商業",       "製造業",
  "784",  "商業",       "保健衛生",
  "785",  "商業",       "保健衛生",
  "793",  "その他",     "製造業",
  "794",  "その他",     "商業",
  "795",  "その他",     "商業",
  "796",  "その他",     "商業",
  "801",  "接客娯楽",   "その他",
  "802",  "接客娯楽",   "その他",
  "851",  "保健衛生",   "その他",
  "921",  "その他",     "製造業"
)

# NOTE: the census axis of one table read as size class and JSIC number. The industry axis is the one with the most
# codes. The two-digit JSIC number is the code (2021, 2024) or the head of the name.
census_axes <- function(tag, year){
  spec <- tables |> filter(tag == !!tag, year == !!year)
  v    <- read_rds(file.path(DATA, sprintf("estat_%s_%d.rds", tag, year))) |>
    mutate(val = suppressWarnings(as.numeric(`$`))) |>
    filter(!is.na(val))
  catcols <- setdiff(grep("^@cat", names(v), value = TRUE), paste0("@", spec$sizecol))
  indcol  <- catcols[which.max(map_int(catcols, ~ n_distinct(v[[.x]])))]
  v |>
    inner_join(classes(spec$id, spec$sizecol) |> inner_join(classtobin, by = c("name" = "class")) |> select(code, bin),
               by = setNames("code", paste0("@", spec$sizecol))) |>
    inner_join(classes(spec$id, str_remove(indcol, "^@")) |> rename(indname = name), by = setNames("code", indcol)) |>
    rename(indcode = all_of(indcol))
}

# NOTE: regular employees by JSIC major group summed into the groups
denind <- map_dfr(BENCHMARK, function(y){
  census_axes("ind", y) |>
    mutate(num = as.integer(coalesce(if_else(str_detect(indcode, "^[0-9]{2}$"), indcode, NA),
                                     str_match(indname, "^[[:space:]]*([0-9]{2})")[, 2]))) |>
    filter(!is.na(num)) |>
    left_join(GRPMAP, by = join_by(between(num, from, to))) |>
    summarise(value = sum(val), .by = c(grp, bin)) |>
    mutate(year = y)
})
stopifnot(!anyNA(denind$grp))

# NOTE: the moved minor groups, from the all-industry table (minor group x size). In 2009 the codes are serial
# numbers, so the minor-group number is read from the name before 2021.
submoves <- map_dfr(BENCHMARK, function(y){
  census_axes("reg", y) |>
    mutate(minor = coalesce(str_match(indname, "^[[:space:]]*([0-9]{3})(?![0-9A-Z])")[, 2],
                            if_else(y >= 2021 & str_detect(indcode, "^[0-9]{3}$"), indcode, NA))) |>
    inner_join(SUBMOVE, by = "minor") |>
    summarise(value = sum(val), .by = c(from, to, bin)) |>
    mutate(year = y)
})
stopifnot(nrow(distinct(submoves, from, to)) == nrow(distinct(SUBMOVE, from, to)))

# NOTE: cells without a row (cargo handling, made only of moved minor groups, and livestock and fisheries at 300 or
# more from 2012) start from 0 before the move
denind <- denind |>
  complete(grp = c(unique(GRPMAP$grp), "貨物取扱業"), bin = BINS, year = BENCHMARK, fill = list(value = 0)) |>
  left_join(submoves |> summarise(out = sum(value), .by = c(from, bin, year)), by = c("grp" = "from", "bin", "year")) |>
  left_join(submoves |> summarise(inn = sum(value), .by = c(to, bin, year)),   by = c("grp" = "to", "bin", "year")) |>
  mutate(value = value - coalesce(out, 0) + coalesce(inn, 0)) |>
  select(grp, bin, year, value)
denind |> filter(value == 0)
# FOOTNOTE: one cell, livestock and fisheries at 300 or more in 2016 (no row in the census tables, which omit zeros)
stopifnot(all(denind$value >= 0), sum(denind$value == 0) == 1)

# NOTE: the groups leave out establishments whose industry is undetermined (格付不能), so they fall slightly short of
# all industries
denind |> summarise(groups = sum(value), .by = year) |>
  left_join(reg |> summarise(all = sum(value), .by = year), by = "year") |>
  mutate(pct = groups / all * 100)

ind <- map_dfr(unique(denind$grp), ~ interpolate(denind |> filter(grp == .x)) |> mutate(grp = .x)) |>
  left_join(numind, by = c("grp", "bin", "year")) |>
  mutate(bin = factor(bin, BINS)) |>
  arrange(grp, year, bin)
stopifnot(nrow(ind) == 11 * 102, !anyNA(ind))

ind |>
  transmute(year, industry = grp, size = bin, deaths = death, reported_injuries = injury,
            deaths_published = death_pub, reported_injuries_published = injury_pub,
            regular_employee_years = round(py)) |>
  write_excel_csv("output/panel_industry.csv")

# NOTE: the correspondence for checking (Appendix Table A1 in summary): every JSIC major group and every moved minor
# group, with its 2021 name and 2021 regular employees, and the reason where the placement is not obvious.
# Source: 業種区分一覧表 (correspondence between the accident classification and JSIC 2013) [horei2015]; employee
# shares of detailed groups from the 2016 Economic Census.
GRP_EN <- c("農林業" = "Agriculture and forestry", "畜産・水産業" = "Livestock and fisheries", "鉱業" = "Mining",
            "建設業" = "Construction", "製造業" = "Manufacturing", "運輸交通業" = "Transport",
            "貨物取扱業" = "Cargo handling", "商業" = "Commerce", "保健衛生" = "Health care and hygiene",
            "接客娯楽" = "Hospitality and amusement", "その他" = "Other services")
GRPNOTE <- tribble(
  ~jsic, ~note,
  "01",  "012 livestock farming is moved to livestock and fisheries; 0134 livestock services (3% of 013 in 2016) belong there too but cannot be separated",
  "02",  "Hunting within 029 belongs to livestock and fisheries but cannot be separated",
  "33",  "Electricity, gas and water are manufacturing in the accident statistics",
  "34",  "Electricity, gas and water are manufacturing in the accident statistics",
  "35",  "Electricity, gas and water are manufacturing in the accident statistics",
  "36",  "Electricity, gas and water are manufacturing in the accident statistics",
  "39",  "Software is education and research, information processing is other business, and part of information services is commerce, which cannot be separated",
  "41",  "411 film production is film and theatre; 413 and 414 are moved to commerce (their printing parts are manufacturing but cannot be separated)",
  "44",  "444 is moved to cargo handling",
  "47",  "Warehousing is commerce in the accident statistics",
  "48",  "481-483 are moved to cargo handling, 484 to manufacturing and 489 to other services",
  "49",  "Postal services are communications",
  "55",  "5598 brokers are finance and advertising but cannot be separated",
  "68",  "681 is moved to commerce; 682 real estate agents are finance and advertising",
  "69",  "Real estate rental is commerce in the accident statistics",
  "70",  "Goods rental is commerce in the accident statistics",
  "72",  "Not listed in the correspondence, so other business",
  "73",  "Advertising is finance and advertising",
  "77",  "Take-out and delivery meals are retail trade, so commerce",
  "78",  "Barbers and beauty salons are commerce; 781 is moved to manufacturing, 784 and 785 to health care and hygiene",
  "79",  "Travel agencies are finance and advertising; 793 is moved to manufacturing, 794-796 to commerce",
  "80",  "801 and 802 are moved to other services (film and theatre); 8048 fitness clubs (29% of 804 in 2016) are education and research but cannot be separated",
  "83",  "8361 dental laboratories (27% of 836 in 2016) are manufacturing but cannot be separated",
  "85",  "851 is moved to other services",
  "86",  "Post offices are communications",
  "87",  "Not listed in the correspondence, so other business",
  "89",  "Vehicle maintenance is manufacturing in the accident statistics",
  "90",  "Machine repair is manufacturing in the accident statistics",
  "91",  "Injuries of agency workers are counted in the industry of the host, so this group's denominator is too large",
  "92",  "921 is moved to manufacturing (printing); 922 cleaning is cleaning and slaughtering",
  "012", "Livestock farming",
  "413", "Newspapers are commerce (other commerce); their printing parts are manufacturing",
  "414", "Publishing is commerce (other commerce); its printing parts are manufacturing",
  "444", "Land cargo handling",
  "481", "Port cargo handling",
  "482", "Land cargo handling",
  "483", "Land or port cargo handling",
  "484", "Packing is manufacturing (other manufacturing)",
  "489", "Not listed under transport or cargo handling, so other business",
  "681", "Other commerce",
  "781", "Laundries are manufacturing; 7812 laundry agencies (16% in 2016) are finance and advertising",
  "784", "Public baths are health care and hygiene",
  "785", "Public baths are health care and hygiene",
  "793", "Other manufacturing",
  "794", "Other commerce",
  "795", "7952 cemetery management (54% in 2016) is commerce; 7951 crematoria are cleaning and slaughtering",
  "796", "7961 funeral services (55% in 2016) are commerce; 7962 wedding halls (35%) are hospitality and amusement",
  "801", "Cinemas are film and theatre",
  "802", "Film and theatre",
  "851", "Social insurance offices are government offices; the rest is not listed, so other business",
  "921", "Printing and bookbinding are manufacturing"
)

major2021 <- census_axes("ind", 2021) |>
  mutate(num = as.integer(coalesce(if_else(str_detect(indcode, "^[0-9]{2}$"), indcode, NA),
                                   str_match(indname, "^[[:space:]]*([0-9]{2})")[, 2]))) |>
  filter(!is.na(num)) |>
  left_join(GRPMAP, by = join_by(between(num, from, to))) |>
  summarise(employees_2021 = sum(val), .by = c(num, indname, grp)) |>
  transmute(level = "major", jsic = sprintf("%02d", num), name_ja = str_remove(indname, "^[[:space:]]*[0-9]{2}[[:space:]]*"),
            grp, employees_2021)
minor2021 <- census_axes("reg", 2021) |>
  filter(indcode %in% SUBMOVE$minor) |>
  summarise(employees_2021 = sum(val), .by = c(indcode, indname)) |>
  left_join(SUBMOVE, by = c("indcode" = "minor")) |>
  transmute(level = "minor", jsic = indcode, name_ja = indname, grp = to, employees_2021)

jsicgroups <- bind_rows(major2021, minor2021) |>
  mutate(group = GRP_EN[grp]) |>
  left_join(GRPNOTE, by = "jsic") |>
  mutate(note = replace_na(note, "")) |>
  select(level, jsic, name_ja, group, employees_2021, note) |>
  arrange(jsic)
jsicgroups |> count(level)
# FOOTNOTE: 95 major groups (01-95) and 21 minor groups
stopifnot(sum(jsicgroups$level == "major") == 95, sum(jsicgroups$level == "minor") == nrow(SUBMOVE),
          !anyNA(jsicgroups$group), all(GRPNOTE$jsic %in% jsicgroups$jsic))
write_excel_csv(jsicgroups, "output/jsic_groups.csv")

## Tables-----
# NOTE: rates per 100,000 employee-years, pooled as sum of counts over sum of employee-years
rates <- function(d, by) d |>
  summarise(death = sum(death), injury = sum(injury), py = sum(py), .by = all_of(by)) |>
  mutate(fatal = death / py * 1e5, reported = injury / py * 1e5)

# NOTE: industry-adjusted rates by direct standardization. Each group's rates are weighted by its share of the
# employee-years of the groups in the data given, so the standard is the industry mix of all size classes together of
# the years and industries in that row. Weighted the same way, the groups' own rates give back the crude total.
adjust <- function(d){
  w <- rates(d, "grp") |> transmute(grp, w = py / sum(py))
  rates(d, c("grp", "bin")) |>
    mutate(bin = as.character(bin)) |>
    left_join(w, by = "grp") |>
    summarise(fatal = sum(w * fatal), reported = sum(w * reported), .by = bin)
}
indx <- ind |> filter(grp != "建設業")

### Table 1-----
t1 <- rates(dat, "bin") |>
  left_join(adjust(indx) |> transmute(bin = factor(bin, BINS), fatal_adj = fatal, reported_adj = reported), by = "bin")
t1 |>
  mutate(death_pct = death / sum(death) * 100, injury_pct = injury / sum(injury) * 100,
         py_000 = py / 1e3, py_pct = py / sum(py) * 100) |>
  select(bin, death, death_pct, injury, injury_pct, py_000, py_pct, fatal, fatal_adj, reported, reported_adj) |>
  print(width = Inf)
rates(dat, NULL)

# NOTE: ranks of the six classes by crude and adjusted rates
t1 |>
  transmute(bin, across(c(fatal, fatal_adj, reported, reported_adj), ~ rank(-.x))) |>
  print(width = Inf)

# NOTE: Table 1 note c, the share of employee-years in the benchmark years; note e, the mean size of the top class
dat |> summarise(benchmark_pct = sum(py[year %in% BENCHMARK]) / sum(py) * 100)
nocon |> left_join(est_nocon, by = c("bin", "year"), suffix = c("", "_est")) |>
  filter(bin == "300+") |> summarise(mean_size = sum(value) / sum(value_est))

### Table 2-----
# NOTE: industry-adjusted rates in the three periods (2009-2014 holds the benchmark years under the earlier definition
# of regular employees, 2020-2025 the years from COVID-19), with the published counts including COVID-19, with the
# benchmark years only (no interpolation) and for all industries (construction included). Each is standardized to the
# industry mix of its own years and industries. The total is the crude rate of the row from the series of Table 1,
# which the adjustment gives back but for the 0.2% of employee-years of establishments with no industry assigned.
# Persons engaged are not used as a denominator, because sole proprietors, unpaid family workers and paid officers are
# not workers and never enter the numerator.
sens <- list(
  main      = list(dat, indx),
  p2009     = list(dat |> filter(year <= 2014), indx |> filter(year <= 2014)),
  p2015     = list(dat |> filter(between(year, 2015, 2019)), indx |> filter(between(year, 2015, 2019))),
  p2020     = list(dat |> filter(year >= 2020), indx |> filter(year >= 2020)),
  covid     = list(dat |> mutate(death = death_pub, injury = injury_pub), indx |> mutate(death = death_pub, injury = injury_pub)),
  benchmark = list(dat |> filter(year %in% BENCHMARK), indx |> filter(year %in% BENCHMARK)),
  all       = list(all, ind)
)

t2 <- imap_dfr(sens, ~ bind_rows(adjust(.x[[2]]), rates(.x[[1]], NULL) |> transmute(bin = "Total", fatal, reported)) |>
                 mutate(analysis = .y))

t2 |>
  pivot_longer(c(fatal, reported), names_to = "outcome") |>
  mutate(rank = rank(if_else(bin == "Total", NA, -value), na.last = "keep"), .by = c(analysis, outcome)) |>
  mutate(cell = if_else(outcome == "fatal", sprintf("%.2f", value), sprintf("%.0f", value)),
         cell = if_else(is.na(rank), cell, sprintf("%s (%d)", cell, as.integer(rank)))) |>
  select(outcome, analysis, bin, cell) |>
  pivot_wider(names_from = bin, values_from = cell) |>
  select(outcome, analysis, Total, all_of(BINS)) |>
  arrange(outcome, match(analysis, names(sens))) |>
  print(n = Inf, width = Inf)

# NOTE: crude rates of the same rows, quoted in the text (the fold differences with construction)
imap_dfr(list(main = dat, all = all), ~ rates(.x, "bin") |> mutate(analysis = .y)) |>
  select(analysis, bin, fatal, reported) |>
  print(n = Inf)

### Appendix Table A2-----
# NOTE: the rates of each industry group with the groups' totals in the first column, ordered by employee-years.
# Construction, last, is the construction removed from Table 1 (JSIC division D), so that it and Table 1 add up to all
# industries. Share is of the employee-years of all industries.
bind_rows(rates(indx, c("grp", "bin")),
          rates(indx, "grp") |> mutate(bin = "Total"),
          rates(cons, "bin") |> mutate(grp = "建設業", bin = as.character(bin)),
          rates(cons, NULL) |> mutate(grp = "建設業", bin = "Total")) |>
  pivot_longer(c(fatal, reported), names_to = "outcome") |>
  select(outcome, grp, bin, value) |>
  pivot_wider(names_from = bin, values_from = value) |>
  left_join(rates(ind, "grp") |> transmute(grp, share = py / sum(py) * 100), by = "grp") |>
  arrange(outcome, grp == "建設業", desc(share)) |>
  select(outcome, grp, share, Total, all_of(BINS)) |>
  mutate(across(where(is.numeric), ~ if_else(outcome == "fatal", round(.x, 2), round(.x)))) |>
  print(n = Inf, width = Inf)

### Construction in the text-----
# NOTE: counts and employee-years of construction alone, quoted in the text
t5 <- rates(cons, "bin")
t5 |>
  mutate(death_pct = death / sum(death) * 100, injury_pct = injury / sum(injury) * 100,
         py_000 = py / 1e3, py_pct = py / sum(py) * 100) |>
  select(bin, death, death_pct, injury, injury_pct, py_000, py_pct, fatal, reported) |>
  print(width = Inf)
rates(cons, NULL)

# NOTE: construction's share of all industries in each class
rates(all, "bin") |>
  left_join(t5, by = "bin", suffix = c("", "_con")) |>
  transmute(bin, death_pct = death_con / death * 100, injury_pct = injury_con / injury * 100, py_pct = py_con / py * 100)
