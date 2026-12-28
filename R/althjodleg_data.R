# ==============================================================================
# ALÞJÓÐLEGUR SAMANBURÐUR - stýrivextir, verðbólga og 10 ára vextir
# ==============================================================================
#
# Skrifar data/altjodlegar.csv (lesið í kafla 14.0.0 í R/data_preparation.R):
#   country | rate_numeric | cpi_yoy | real_policy_rate | yield_10y |
#   rate_date | cpi_date | yield_date
# Gildin sem brot (0,05 = 5%), dagsetningarnar segja hvenær hvert gildi á við. Keyrt daglega kl. 16:00 (sjá R/schedule.R).
#
# HEIMILDIR (allar opinberar og opnar - engin vafraskröpun):
#   Stýrivextir  Seðlabanki hvers lands (kafli 2.0.0), BIS WS_CBPOL til vara
#                og fyrir Nýja-Sjáland
#   Verðbólga    BIS, WS_LONG_CPI - VNV hvers lands, 12 mánaða breyting (%)
#                  https://data.bis.org/topics/CPI
#                Evrusvæðið = XM (HICP evrusvæðisins). Nýja-Sjáland birtir
#                aðeins ársfjórðungslega - BIS endurtekur það mánaðarlega.
#                Ísland: Hagstofan, sett inn í R/data_preparation.R (14.0.0).
#   10 ára vextir OECD, DF_FINMARK, "IRLT" (langtímavextir ríkisbréfa,
#                  mánaðarmeðaltal). Evrusvæðið = Þýskaland (þýska Bund-bréfið).
#                Ísland vantar hjá OECD -> Seðlabankinn, XML röð 30103
#                  ("Par-vextir (FLVR) óverðtryggt, 10 ár"), meðaltal sama
#                  mánaðar og OECD-tölurnar.
#
# ATH. áður var verðbólga og 10 ára vextir skrapað af Trading Economics með
# headless Chrome. TE byrjaði að loka á það (HTTP 403) og gögnin stóðu í stað
# frá október 2026 - þess vegna var skipt yfir í opinberu heimildirnar hér.
# Stýrivextir komu af cbrates.com, sem hætti 4. desember 2026.
# Munur: verðbólgan er sú sama (opinber VNV), en 10 ára vextir eru nú
# mánaðarmeðaltal síðasta heila mánaðar í stað dagsgildis.
#
# VILLUVARNIR: hver heimild er sótt sér (með endurtekningu og skyndiminni,
# sjá R/villuvarnir.R) og nýjasta gildið valið, að síðustu útgáfu
# data/altjodlegar.csv meðtalinni (kafli 5.0.0). Skriftan á því aldrei að
# stöðvast og skráin missir aldrei land. Síðan birtir aldur gildanna.
# ==============================================================================

# 1.0.0 SETUP ----

# Must come before any library() call: points .libPaths() at the machine-wide
# package library and loads credentials from a real local file rather than
# through HOME/~. See C:/R/rwd_setup.R.
source("C:/R/rwd_setup.R")

library(tidyverse)
library(httr2)

setwd("c:/Users/hd/Rwd/verdbolguskyrsla")

source("R/villuvarnir.R")
source("R/sedlabanki_data.R") # si_xml_series(), si_cache_dir

out_path <- "data/altjodlegar.csv"

# Löndin og kóði hvers þeirra í hverri heimild. Röðin hér er röðin í skránni.
# (Áður varð hvert land sem passaði ekki að "Noregur" - nú er allt skýrt.)
lond_tbl <- tribble(
  ~country       , ~bis , ~oecd ,
  "Evrusvæðið"   , "XM" , "DEU" ,
  "Bretland"     , "GB" , "GBR" ,
  "Bandaríkin"   , "US" , "USA" ,
  "Kanada"       , "CA" , "CAN" ,
  "Ísland"       , "IS" , NA    ,
  "Pólland"      , "PL" , "POL" ,
  "Svíþjóð"      , "SE" , "SWE" ,
  "Sviss"        , "CH" , "CHE" ,
  "Nýja Sjáland" , "NZ" , "NZL" ,
  "Noregur"      , "NO" , "NOR" ,
  "Danmörk"      , "DK" , "DNK"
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

# BIS gefur út heilar gagnatöflur sem zip-skrár (uppfærðar um það bil vikulega).
# Þær eru notaðar í stað SDMX-þjónustunnar (stats.bis.org), sem svaraði 503 í
# desember 2026. Skilar land (tveggja stafa kóði) | period | value.
bis_bulk <- function(tafla, tidni, eining = NULL, fra) {
  zip <- download_tmp(paste0("https://data.bis.org/static/bulk/", tafla, "_csv_flat.zip"), fileext = ".zip")
  on.exit(unlink(zip))
  skra <- unzip(zip, list = TRUE)$Name[1]
  x <- read_csv(
    unz(zip, skra),
    # Heiti stuðlanna eru "REF_AREA:Reference area" o.s.frv.
    col_select = matches("^(FREQ|REF_AREA|UNIT_MEASURE|TIME_PERIOD|OBS_VALUE):"),
    col_types = cols(.default = "c"),
    show_col_types = FALSE
  )
  names(x) <- str_remove(names(x), ":.*")
  if (!is.null(eining)) x <- filter(x, str_starts(UNIT_MEASURE, eining))
  x |>
    filter(TIME_PERIOD >= fra, str_starts(FREQ, tidni)) |>
    transmute(land = str_sub(REF_AREA, 1, 2), period = TIME_PERIOD, value = suppressWarnings(as.numeric(OBS_VALUE))) |>
    filter(!is.na(value), land %in% lond_tbl$bis)
}

saekja_texta <- function(url) {
  request(url) |> req_timeout(60) |> req_perform() |> resp_body_string(encoding = "UTF-8")
}
saekja_csv <- function(url, ...) read_delim(I(saekja_texta(url)), show_col_types = FALSE, ...)

# Seðlabankarnir sjálfir. Hvert fall skilar stýrivöxtum dagsins í prósentum.
# Nýja-Sjáland (RBNZ) lokar á sjálfvirkar fyrirspurnir og kemur því frá BIS.
styrivextir <- list(
  # Innlánsvextir (deposit facility rate)
  "Evrusvæðið" = \() saekja_csv(
    "https://data-api.ecb.europa.eu/service/data/FM/D.U2.EUR.4F.KR.DFR.LEV?lastNObservations=1&format=csvdata",
    delim = ","
  )$OBS_VALUE,
  "Bretland" = \() last(saekja_csv(paste0(
    "https://www.bankofengland.co.uk/boeapps/database/_iadb-fromshowcolumns.asp?csv.x=yes&Datefrom=",
    # Enskt mánaðarheiti, óháð tungumáli vélarinnar
    format(today() - 30, "%d/"), month.abb[month(today() - 30)], format(today() - 30, "/%Y"),
    "&Dateto=now&SeriesCodes=IUDBEDR&CSVF=TN&UsingCodes=Y&VPD=Y&VFD=N"
  ), delim = ",")$IUDBEDR),
  # Miðgildi vaxtabils bandaríska seðlabankans
  "Bandaríkin" = \() {
    r <- jsonlite::fromJSON(saekja_texta("https://markets.newyorkfed.org/api/rates/unsecured/effr/last/1.json"))$refRates
    mean(c(r$targetRateFrom, r$targetRateTo))
  },
  "Kanada" = \() {
    r <- jsonlite::fromJSON(saekja_texta("https://www.bankofcanada.ca/valet/observations/V39079/json?recent=1"))
    as.numeric(r$observations$V39079$v)
  },
  "Ísland" = \() last(si_xml_series(17923, from = format(today() - 30, "%Y-%m-%d"))$value),
  "Pólland" = \() {
    saekja_texta("https://static.nbp.pl/dane/stopy/stopy_procentowe.xml") |>
      str_match('id="ref"[^>]*oprocentowanie="([^"]+)"') |>
      _[, 2] |>
      str_replace(",", ".") |>
      as.numeric()
  },
  "Svíþjóð" = \() jsonlite::fromJSON(saekja_texta(
    "https://api.riksbank.se/swea/v1/Observations/Latest/SECBREPOEFF"
  ))$value,
  "Sviss" = \() last(saekja_csv(paste0(
    "https://data.snb.ch/api/cube/snbgwdzid/data/csv/en?dimSel=D0(LZ)&fromDate=", today() - 30
  ), delim = ";", skip = 3)$Value),
  "Noregur" = \() saekja_csv(
    "https://data.norges-bank.no/api/data/IR/B.KPRA.SD.R?format=csv&lastNObservations=1&locale=en",
    delim = ";"
  )$OBS_VALUE,
  # Viðskiptareikningsvextir (FOL). Fyrsta rate="X,XX" eigindið er nýjasta gildið.
  "Danmörk" = \() {
    saekja_texta("https://www.nationalbanken.dk/interestrates?lang=da&format=xml&typeCodes=FOL") |>
      str_extract('(?<=rate=")[^"]+') |>
      str_replace(",", ".") |>
      as.numeric()
  }
)

# `rate_date` er dagurinn sem gildið var sótt. Hann vistast með afritinu, svo
# hætti heimild að svara eldist gildið og BIS tekur við í kafla 5.0.0.
rates_bein_tbl <- imap(styrivextir, \(f, land) {
  from_source(paste0("Stýrivextir - ", land), "rate_numeric", {
    fetch_cached(paste0("styrivextir_", lond_tbl$bis[lond_tbl$country == land]), \() {
      v <- as.numeric(f())
      if (length(v) != 1 || is.na(v) || v < -2 || v > 30) stop("ótrúlegt gildi: ", paste(v, collapse = " "))
      tibble(country = land, rate_numeric = v / 100, rate_date = today())
    })
  })
}) |>
  list_rbind()

rates_bis_tbl <- from_source("Stýrivextir (BIS)", "rate_numeric", {
  fetch_cached("bis_cbpol", \() bis_bulk("WS_CBPOL", tidni = "D", fra = format(today() - 90))) |>
    mutate(rate_date = ymd(period)) |>
    slice_max(rate_date, n = 1, by = land, with_ties = FALSE) |>
    inner_join(lond_tbl |> select(country, bis), by = c("land" = "bis")) |>
    transmute(country, rate_numeric = value / 100, rate_date)
})


# 3.0.0 VERÐBÓLGA - BIS ----

# WS_LONG_CPI, eining 771 = 12 mánaða breyting í %. Fyrir hvert land er tekið
# NÝJASTA gildið sem er ekki tómt (t.d. vantaði Bandaríkin fyrir október 2026).
# Ísland er yfirskrifað með nýjustu mælingu Hagstofunnar í kafla 14.0.0 í
# R/data_preparation.R, því BIS er um mánuði á eftir henni.
cpi_bis_tbl <- from_source("Verðbólga (BIS)", "cpi_yoy", {
  fetch_cached("bis_cpi_bulk", \() {
    bis_bulk("WS_LONG_CPI", tidni = "M", eining = "771", fra = format(today() - months(18), "%Y-%m"))
  }) |>
    mutate(cpi_date = ym(period)) |>
    slice_max(cpi_date, n = 1, by = land, with_ties = FALSE) |>
    inner_join(lond_tbl |> select(country, bis), by = c("land" = "bis")) |>
    transmute(country, cpi_yoy = value / 100, cpi_date)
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
    transmute(country, yield_10y = OBS_VALUE / 100, yield_date = period)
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
  tibble(country = "Ísland", yield_10y = mean(is_daily$value) / 100, yield_date = month_used)
})

yield_tbl <- bind_rows(yield_oecd_tbl, yield_is_tbl)


# 5.0.0 SAMEINA OG VISTA ----

# Fyrir hvert land og stuðul er NÝJASTA gildið valið úr öllum heimildum og
# síðustu útgáfu skrárinnar. Séu tvö jafngömul gildir sú heimild sem er talin
# fyrr upp. Hætti heimild að svara tekur því sú næsta við um leið og hún er
# komin með nýrra gildi, og skráin missir aldrei land.
velja_nyjasta <- function(gildi, dags, ...) {
  fyrri <- if (!is.null(previous_tbl) && gildi %in% names(previous_tbl)) {
    previous_tbl |>
      transmute(
        country,
        !!gildi := .data[[gildi]],
        # Eldri útgáfur skrárinnar voru án dagsetninga: teljast elstar
        !!dags := coalesce(
          if (dags %in% names(previous_tbl)) as.Date(previous_tbl[[dags]]) else as.Date(NA),
          as.Date("1900-01-01")
        ),
        fyrri = TRUE
      )
  }
  ut <- bind_rows(..., fyrri) |>
    filter(!is.na(.data[[gildi]]), country %in% lond_tbl$country) |>
    slice_max(.data[[dags]], n = 1, by = country, with_ties = FALSE)
  gamalt <- ut$country[ut$fyrri %in% TRUE]
  if (length(gamalt) > 0) {
    log_event("ELDRI", gildi, paste("gildi úr síðustu skrá fyrir:", paste(gamalt, collapse = ", ")))
  }
  vantar <- setdiff(lond_tbl$country, ut$country)
  if (length(vantar) > 0) log_event("VANTAR", gildi, paste(vantar, collapse = ", "))
  ut |>
    select(country, all_of(c(gildi, dags))) |>
    mutate(!!dags := na_if(.data[[dags]], as.Date("1900-01-01")))
}

altjodlegar_upplysingar_tbl <- lond_tbl |>
  select(country) |>
  left_join(velja_nyjasta("rate_numeric", "rate_date", rates_bein_tbl, rates_bis_tbl), by = "country") |>
  left_join(velja_nyjasta("cpi_yoy", "cpi_date", cpi_bis_tbl), by = "country") |>
  left_join(velja_nyjasta("yield_10y", "yield_date", yield_tbl), by = "country") |>
  mutate(real_policy_rate = (1 + rate_numeric) / (1 + cpi_yoy) - 1) |>
  select(country, rate_numeric, cpi_yoy, real_policy_rate, yield_10y, rate_date, cpi_date, yield_date)

print(altjodlegar_upplysingar_tbl)

tryCatch(
  write_csv(altjodlegar_upplysingar_tbl, out_path),
  error = function(e) log_event("VILLA", out_path, paste("gat ekki vistað:", conditionMessage(e)))
)

print_run_summary()
print(paste0("Uppfærslu lokið - ", today()))
