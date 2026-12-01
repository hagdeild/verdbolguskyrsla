# ==============================================================================
# ALÞJÓÐLEGUR SAMANBURÐUR - stýrivextir, verðbólga og 10 ára vextir
# ==============================================================================
#
# Skrifar data/altjodlegar.csv (lesið í kafla 14.0.0 í R/data_preparation.R):
#   country | rate_numeric | cpi_yoy | real_policy_rate | yield_10y
# Allt sem brot (0,05 = 5%). Keyrt daglega kl. 16:00 (sjá R/schedule.R).
#
# HEIMILDIR (allar opinberar og opnar - engin vafraskröpun):
#   Stýrivextir  cbrates.com (HTML-tafla) + Danmarks Nationalbank (XML)
#   Verðbólga    BIS, WS_LONG_CPI - VNV hvers lands, 12 mánaða breyting (%)
#                  https://data.bis.org/topics/CPI
#                Evrusvæðið = XM (HICP evrusvæðisins). Nýja-Sjáland birtir
#                aðeins ársfjórðungslega - BIS endurtekur það mánaðarlega.
#   10 ára vextir OECD, DF_FINMARK, "IRLT" (langtímavextir ríkisbréfa,
#                  mánaðarmeðaltal). Evrusvæðið = Þýskaland (þýska Bund-bréfið).
#                Ísland vantar hjá OECD -> Seðlabankinn, XML röð 30103
#                  ("Par-vextir (FLVR) óverðtryggt, 10 ár"), meðaltal sama
#                  mánaðar og OECD-tölurnar.
#
# ATH. áður var verðbólga og 10 ára vextir skrapað af Trading Economics með
# headless Chrome. TE byrjaði að loka á það (HTTP 403) og gögnin stóðu í stað
# frá október 2026 - þess vegna var skipt yfir í opinberu heimildirnar hér.
# Munur: verðbólgan er sú sama (opinber VNV), en 10 ára vextir eru nú
# mánaðarmeðaltal síðasta heila mánaðar í stað dagsgildis.
#
# VILLUVARNIR: hver heimild er sótt sér (með endurtekningu og skyndiminni,
# sjá R/villuvarnir.R). Vanti gildi fyrir land - hvort sem heimild liggur
# niðri eða landið vantar í svarið - er gildið úr síðustu útgáfu
# data/altjodlegar.csv notað og það skráð í yfirlitinu í lokin. Skriftan á því
# aldrei að stöðvast og skráin missir aldrei land.
# ==============================================================================

# 1.0.0 SETUP ----

# Must come before any library() call: points .libPaths() at the machine-wide
# package library and loads credentials from a real local file rather than
# through HOME/~. See C:/R/rwd_setup.R.
source("C:/R/rwd_setup.R")

library(tidyverse)
library(rvest)
library(httr2)

setwd("c:/Users/hd/Rwd/verdbolguskyrsla")

source("R/villuvarnir.R")
source("R/sedlabanki_data.R") # si_xml_series(), si_cache_dir

out_path <- "data/altjodlegar.csv"

# Löndin og kóði hvers þeirra í hverri heimild. Röðin hér er röðin í skránni.
# (Áður varð hvert land sem passaði ekki að "Noregur" - nú er allt skýrt.)
lond_tbl <- tribble(
  ~country       , ~cbrates               , ~bis , ~oecd ,
  "Evrusvæðið"   , "Eurozone (ECB)"       , "XM" , "DEU" ,
  "Bretland"     , "United Kingdom (BoE)" , "GB" , "GBR" ,
  "Bandaríkin"   , "USA (Fed)"            , "US" , "USA" ,
  "Kanada"       , "Canada (BoC)"         , "CA" , "CAN" ,
  "Ísland"       , "Iceland"              , "IS" , NA    ,
  "Pólland"      , "Poland"               , "PL" , "POL" ,
  "Svíþjóð"      , "Sweden"               , "SE" , "SWE" ,
  "Sviss"        , "Switzerland (SNB)"    , "CH" , "CHE" ,
  "Nýja Sjáland" , "New Zealand"          , "NZ" , "NZL" ,
  "Noregur"      , "Norway"               , "NO" , "NOR" ,
  "Danmörk"      , NA                     , "DK" , "DNK"
)

# Síðasta útgáfa skrárinnar - varaleið fyrir gildi sem vantar.
previous_tbl <- tryCatch(
  read_csv(out_path, show_col_types = FALSE),
  error = function(e) NULL
)

# Keyrir `code` (sem skilar tibble með `country` og einum gildisdálki).
# Mistakist það er skilað tómri töflu og villan skráð - varaleiðin í kafla
# 5.0.0 fyllir þá í gildin.
from_source <- function(name, col, code) {
  tryCatch(
    {
      out <- code
      message(name, ": ", sum(!is.na(out[[col]])), " lönd")
      out
    },
    error = function(e) {
      log_event("VILLA", name, conditionMessage(e))
      message("\n!!! VILLA í '", name, "': ", conditionMessage(e), "\n")
      tibble(country = character(), !!col := numeric())
    }
  )
}


# 2.0.0 STÝRIVEXTIR ----

# cbrates.com: gögnin eru í 3. töflunni; hver gagnalína hefur 6+ reiti:
# 1 = fáni, 2 = vextir ("4.25 %" eða bil "3.50-3.75 %"), 3 = breyting,
# 4 = ör, 5 = "Land | Heiti vaxta", 6 = dagsetning.
scrape_cbrates <- function() {
  # download_tmp(): tímamörk, sjá R/villuvarnir.R
  rows <- read_html(download_tmp("https://www.cbrates.com/")) |>
    html_elements("table") |>
    pluck(3) |>
    html_elements("tr")

  map_dfr(rows, function(row) {
    cells <- row |> html_elements("td") |> html_text2() |> str_squish()
    if (length(cells) < 6 || is.na(cells[2]) || !str_detect(cells[2], "%")) {
      return(NULL)
    }
    rate <- str_remove(cells[2], "\\s*%\\s*$") |>
      str_split_1("-") |>
      as.numeric() |>
      mean() # miðgildi ef bil (t.d. Fed)
    tibble(
      cbrates = str_squish(str_split_fixed(cells[5], "\\|", 2)[1]),
      rate_numeric = rate / 100
    )
  })
}

# Danmarks Nationalbank: XML-straumur fyrir viðskiptareikningsvexti (FOL).
# Fyrsta rate="X,XX" eigindið er nýjasta gildið.
get_denmark_rate <- function() {
  txt <- request(
    "https://www.nationalbanken.dk/interestrates?lang=da&format=xml&typeCodes=FOL"
  ) |>
    req_timeout(60) |>
    req_perform() |>
    resp_body_string(encoding = "UTF-8")
  rate <- str_extract(txt, '(?<=rate=")[^"]+') |>
    str_replace(",", ".") |>
    as.numeric()
  if (is.na(rate)) stop("Fann ekki vexti í XML-straumi Nationalbanken")
  tibble(country = "Danmörk", rate_numeric = rate / 100)
}

rates_tbl <- bind_rows(
  from_source("Stýrivextir (cbrates.com)", "rate_numeric", {
    fetch_cached("cbrates", scrape_cbrates) |>
      inner_join(lond_tbl |> select(country, cbrates), by = "cbrates") |>
      distinct(country, .keep_all = TRUE) |>
      select(country, rate_numeric)
  }),
  from_source("Stýrivextir Danmerkur", "rate_numeric", {
    fetch_cached("nationalbanken_fol", get_denmark_rate)
  })
)


# 3.0.0 VERÐBÓLGA - BIS ----

# BIS SDMX REST: WS_LONG_CPI / <tíðni>.<land>.<eining>, eining 771 = 12 mánaða
# breyting í %. Fyrir hvert land er tekið NÝJASTA gildið sem er ekki tómt (t.d.
# vantaði Bandaríkin fyrir október 2026), en aðeins ef það er innan við 6
# mánaða gamalt - eldra gildi telst vanta (þá er síðasta skrá notuð).
cpi_tbl <- from_source("Verðbólga (BIS)", "cpi_yoy", {
  fetch_cached("bis_cpi", \() {
    request(paste0(
      "https://stats.bis.org/api/v1/data/WS_LONG_CPI/M.",
      paste(lond_tbl$bis, collapse = "+"),
      ".771/all?startPeriod=", format(today() - months(18), "%Y-%m"),
      "&detail=dataonly"
    )) |>
      req_headers(Accept = "application/vnd.sdmx.data+csv;version=1.0.0") |>
      req_timeout(120) |>
      req_perform() |>
      resp_body_string(encoding = "UTF-8") |>
      I() |>
      read_csv(show_col_types = FALSE)
  }) |>
    filter(!is.na(OBS_VALUE)) |>
    mutate(period = ym(TIME_PERIOD)) |>
    filter(period >= floor_date(today(), "month") - months(6)) |>
    slice_max(period, n = 1, by = REF_AREA, with_ties = FALSE) |>
    inner_join(lond_tbl |> select(country, bis), by = c("REF_AREA" = "bis")) |>
    transmute(country, cpi_yoy = OBS_VALUE / 100)
})


# 4.0.0 10 ÁRA VEXTIR - OECD + SEÐLABANKINN ----

# OECD SDMX REST: DF_FINMARK / <land>.M.IRLT.PA.<5 víddir>. Mánaðarmeðaltöl í %.
# Sama 6 mánaða regla og fyrir verðbólguna.
oecd_yield_raw <- tryCatch(
  fetch_cached("oecd_irlt", \() {
    request(paste0(
      "https://sdmx.oecd.org/public/rest/data/OECD.SDD.STES,DSD_STES@DF_FINMARK,4.0/",
      paste(na.omit(lond_tbl$oecd), collapse = "+"),
      ".M.IRLT.PA.....?startPeriod=", format(today() - months(18), "%Y-%m")
    )) |>
      req_headers(Accept = "application/vnd.sdmx.data+csv; charset=utf-8") |>
      req_timeout(120) |>
      req_perform() |>
      resp_body_string(encoding = "UTF-8") |>
      I() |>
      read_csv(show_col_types = FALSE)
  }) |>
    filter(!is.na(OBS_VALUE)) |>
    mutate(period = ym(TIME_PERIOD)) |>
    filter(period >= floor_date(today(), "month") - months(6)) |>
    slice_max(period, n = 1, by = REF_AREA, with_ties = FALSE),
  error = function(e) e
)

yield_oecd_tbl <- from_source("10 ára vextir (OECD)", "yield_10y", {
  if (inherits(oecd_yield_raw, "error")) stop(oecd_yield_raw)
  oecd_yield_raw |>
    inner_join(lond_tbl |> select(country, oecd), by = c("REF_AREA" = "oecd")) |>
    transmute(country, yield_10y = OBS_VALUE / 100)
})

# Ísland: meðaltal daglegra gilda í sama mánuði og flest OECD-gildin eiga við
# (ef OECD-gögn vanta: síðasti heili mánuður).
yield_is_tbl <- from_source("10 ára vextir Íslands (Seðlabankinn)", "yield_10y", {
  month_used <- if (!inherits(oecd_yield_raw, "error") && nrow(oecd_yield_raw) > 0) {
    oecd_yield_raw |> count(period) |> slice_max(n, n = 1, with_ties = FALSE) |> pull(period)
  } else {
    floor_date(today(), "month") - months(1)
  }
  is_daily <- fetch_cached(
    "is_10y_par",
    \() si_xml_series(30103, from = format(today() - months(6), "%Y-%m-%d")),
    dir = si_cache_dir
  ) |>
    filter(floor_date(date, "month") == month_used)
  if (nrow(is_daily) == 0) stop("Engin gildi fyrir ", format(month_used, "%Y-%m"))
  tibble(country = "Ísland", yield_10y = mean(is_daily$value) / 100)
})

yield_tbl <- bind_rows(yield_oecd_tbl, yield_is_tbl)


# 5.0.0 SAMEINA OG VISTA ----

altjodlegar_upplysingar_tbl <- lond_tbl |>
  select(country) |>
  left_join(rates_tbl, by = "country") |>
  left_join(cpi_tbl, by = "country") |>
  left_join(yield_tbl, by = "country")

# Varaleið: gildi sem vantar er tekið úr síðustu útgáfu skrárinnar.
for (col in c("rate_numeric", "cpi_yoy", "yield_10y")) {
  missing <- is.na(altjodlegar_upplysingar_tbl[[col]])
  if (!any(missing)) next
  old <- if (!is.null(previous_tbl) && col %in% names(previous_tbl)) {
    previous_tbl[[col]][match(altjodlegar_upplysingar_tbl$country, previous_tbl$country)]
  } else {
    rep(NA_real_, nrow(altjodlegar_upplysingar_tbl))
  }
  filled <- missing & !is.na(old)
  if (any(filled)) {
    altjodlegar_upplysingar_tbl[[col]][filled] <- old[filled]
    log_event("ELDRI", col, paste0(
      "gildi úr síðustu skrá fyrir: ",
      paste(altjodlegar_upplysingar_tbl$country[filled], collapse = ", ")
    ))
  }
  if (any(missing & !filled)) {
    log_event("VANTAR", col, paste(
      altjodlegar_upplysingar_tbl$country[missing & !filled], collapse = ", "
    ))
  }
}

altjodlegar_upplysingar_tbl <- altjodlegar_upplysingar_tbl |>
  mutate(real_policy_rate = (1 + rate_numeric) / (1 + cpi_yoy) - 1) |>
  select(country, rate_numeric, cpi_yoy, real_policy_rate, yield_10y)

print(altjodlegar_upplysingar_tbl)

tryCatch(
  write_csv(altjodlegar_upplysingar_tbl, out_path),
  error = function(e) log_event("VILLA", out_path, paste("gat ekki vistað:", conditionMessage(e)))
)

print_run_summary()
print(paste0("Uppfærslu lokið - ", today()))
