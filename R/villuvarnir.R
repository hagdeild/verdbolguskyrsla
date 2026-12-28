# ==============================================================================
# VILLUVARNIR - svo að R/data_preparation.R klárist ALLTAF
# ==============================================================================
#
# Sourced efst í R/data_preparation.R (á eftir library(tidyverse), á undan
# R/sedlabanki_data.R sem notar fetch_cached()).
#
# Fjögur lög af vörnum:
#
#  0. download_tmp() / req_net_limits() - öll netköll hafa tímamörk, svo að
#     þjónn sem hættir að svara getur ekki látið keyrsluna hanga.
#
#  1. fetch_cached() / hagstofa_csv2() - hvert niðurhal (Hagstofa, Eurostat,
#     Seðlabanki) er reynt aftur ef það mistekst. Takist það er niðurstaðan
#     vistuð í data/cache/<nafn>.rds (Seðlabankinn: data/sedlabanki_cache/).
#     Mistakist það er síðasta góða afrit notað, með viðvörun. Svar sem lítur
#     ekki rétt út (engar línur eða rangur fjöldi stuðla - t.d. þegar Hagstofan
#     breytir vistaðri fyrirspurn) telst misheppnað og skrifar EKKI yfir gott
#     afrit.
#
#  2. run_step() - hver kafli keyrir í eigin umhverfi. Takist hann eru allar
#     breytur hans færðar yfir í aðalumhverfið. Mistakist hann er villan skráð,
#     ENGIN breyta úr kaflanum verður til (ekkert hálfunnið situr eftir) og
#     keyrslan heldur áfram. Kaflar sem nota úttak hans mistakast þá líka
#     ("object ... not found") og eru skráðir.
#
#  3. collect_outputs() - við vistun er hver tafla sótt eftir nafni. Vanti hana
#     eða sé hún tóm er notuð sama tafla úr SÍÐUSTU .rds-skrá, svo Power BI fær
#     alltaf allar töflur - í versta falli gamlar.
#
# Í lokin prentar print_run_summary() yfirlit yfir allt sem fór úrskeiðis (í
# áætlaðri keyrslu lendir það í R/data_preparation.log).
#
# Skráningarstig í yfirlitinu:
#   VILLA  kafli mistókst (úttak hans kemur úr síðustu keyrslu, sjá ELDRI)
#   AFRIT  niðurhal mistókst, notað var vistað afrit (gögnin geta verið gömul)
#   ELDRI  tafla í .rds-skrá er úr síðustu keyrslu, ekki þessari
#   VANTAR tafla varð ekki til og er ekki heldur til úr fyrri keyrslu (tóm)
#   ATH    tafla varð til en stuðlar hennar eru aðrir en síðast
# ==============================================================================

cache_dir <- "data/cache"

keyrsla_log <- new.env()
keyrsla_log$events <- list()

log_event <- function(level, what, msg = "") {
  # Villuboð frá httr2/curl eru oft margar línur - ein lína í yfirlitinu.
  msg <- str_squish(paste(msg, collapse = " "))
  keyrsla_log$events[[length(keyrsla_log$events) + 1]] <-
    tibble(time = Sys.time(), level = level, what = what, msg = msg)
  invisible(NULL)
}

# Skilar NULL ef `x` lítur rétt út, annars lýsingu á vandanum.
check_shape <- function(x, n_col = NULL, min_rows = 1) {
  if (!is.data.frame(x)) return(NULL)
  if (nrow(x) < min_rows) return(paste0("aðeins ", nrow(x), " línur"))
  if (!is.null(n_col) && ncol(x) != n_col) {
    return(paste0(ncol(x), " stuðlar í stað ", n_col, " (", paste(names(x), collapse = " | "), ")"))
  }
  NULL
}


# 0.1.0 TÍMAMÖRK Á NETKÖLLUM ----

# Netkall án tímamarka hangir AÐ EILÍFU ef þjónn tekur við tengingu en svarar
# aldrei (prófað: read_csv2(url), xml2::read_xml(url), rvest::read_html(url),
# httr::GET() og httr2 án req_timeout() hanga öll). Þá klárast keyrslan aldrei,
# ekkert er vistað eða ýtt, og Task Scheduler ræsir ekki næstu daga á meðan.
# (setTimeLimit() dugar EKKI: í Rscript sleppur villan framhjá tryCatch og
# stöðvar alla skriftuna.)
#
# REGLA: ekkert netkall má vera án tímamarka. Sæktu skrár með download_tmp()
# og lestu svo staðbundnu skrána; settu req_net_limits() á öll httr2-köll og
# httr::timeout(http_timeout) á httr-köll.
http_timeout <- 300 # s, hámarkstími alls niðurhals

# Hættir ef ekkert berst í 60 s eða heildartíminn fer yfir http_timeout.
req_net_limits <- function(req) {
  req |>
    httr2::req_timeout(http_timeout) |>
    httr2::req_options(low_speed_limit = 1, low_speed_time = 60)
}

# Sækir `url` í tímabundna skrá og skilar slóðinni á hana.
download_tmp <- function(url, fileext = "") {
  tmp <- tempfile(fileext = fileext)
  httr2::request(url) |>
    req_net_limits() |>
    httr2::req_perform(path = tmp)
  tmp
}


# 1.0.0 NIÐURHAL MEÐ SKYNDIMINNI ----

# `fetch` er fall án viðfanga sem sækir gögnin. `n_col` (valfrjálst) er
# fjöldi stuðla sem svarið á að hafa.
fetch_cached <- function(name, fetch, dir = cache_dir, tries = 2, n_col = NULL,
                         min_rows = 1) {
  path <- file.path(dir, paste0(name, ".rds"))
  err <- "óþekkt villa"
  for (i in seq_len(tries)) {
    out <- tryCatch(fetch(), error = function(e) e)
    if (!inherits(out, "error")) {
      problem <- check_shape(out, n_col, min_rows)
      if (is.null(problem)) {
        try({
          dir.create(dir, showWarnings = FALSE, recursive = TRUE)
          write_rds(out, path)
        })
        return(out)
      }
      out <- simpleError(paste("svarið lítur ekki rétt út:", problem))
    }
    err <- conditionMessage(out)
    if (i < tries) Sys.sleep(5)
  }
  if (!file.exists(path)) {
    stop("Niðurhal '", name, "' mistókst og ekkert vistað afrit er til: ", err, call. = FALSE)
  }
  msg <- paste0("niðurhal mistókst, nota afrit frá ",
                format(file.mtime(path), "%Y-%m-%d"), ": ", err)
  log_event("AFRIT", name, msg)
  warning("'", name, "' - ", msg, call. = FALSE)
  read_rds(path)
}

# Vistuð fyrirspurn (sq/<guid>) eða önnur CSV-slóð hjá Hagstofu.
# `...` fer beint í read_csv2 (t.d. na = ".").
# ATH. fyrsta viðfangið má EKKI heita `name`: R leyfir styttingar á heitum
# viðfanga, svo na = "." myndi lenda í `name` en ekki í read_csv2.
hagstofa_csv2 <- function(cache_name, url, n_col = NULL, ...) {
  fetch_cached(
    cache_name,
    \() read_csv2(download_tmp(url), show_col_types = FALSE, ...),
    n_col = n_col
  )
}

# PxWeb API Hagstofu (POST) - skilar ÖLLUM mánuðum töflunnar.
# Vistuðu fyrirspurnirnar (sq/<guid>) geyma ákveðið mánaðaval og skila því ekki
# alltaf fyrstu mánuðum töflunnar. Vanti þá byrjar 12 mánaða breytingin of
# seint og gat myndast í myndritum þar sem eldri röðin endar.
#   table  slóð töflunnar undir 1_vnv, t.d. "2_undirvisitolur/VIS01300.px"
#   query  nafngreindur listi: heiti breytu = kóðar sem á að velja. Breytur
#          sem ekki eru nefndar (þ.m.t. Mánuður) koma í heild sinni.
#   lidir  heiti liðanna sem beðið er um, eins og þau standa fremst í heiti
#          stuðlanna í svarinu, t.d. c("Vísitala", "Vægi, %").
# Svarið er breitt ("<liður> <flokkur>") en er snúið í langt form:
#   date (t.d. "2025M01") | flokkur | einn stuðull á hvern lið.
# Tölurnar eru í réttum kvarða (103.6), en read_csv2 í hagstofa_csv2() les
# sömu tölu úr vistaðri fyrirspurn sem 1036.
hagstofa_api <- function(cache_name, table, query, lidir = "Vísitala") {
  fetch_cached(
    cache_name,
    \() {
      request(paste0(
        "https://px.hagstofa.is/pxis/api/v1/is/Efnahagur/visitolur/1_vnv/",
        table
      )) |>
        req_body_json(list(
          query = unname(imap(query, \(kodar, breyta) list(
            code = breyta,
            selection = list(filter = "item", values = as.list(kodar))
          ))),
          response = list(format = "csv")
        )) |>
        req_timeout(120) |>
        req_perform() |>
        resp_body_string(encoding = "UTF-8") |>
        I() |>
        read_csv(na = ".", show_col_types = FALSE) |>
        rename(date = 1) |>
        pivot_longer(
          cols = -date,
          names_to = c(".value", "flokkur"),
          names_pattern = paste0("^(", paste(lidir, collapse = "|"), ") (.*)$")
        ) |>
        select(date, flokkur, all_of(lidir))
    },
    n_col = 2 + length(lidir)
  )
}


# 2.0.0 KAFLAR ----

# Notkun:
#   run_step("2.1.0 Verðbólga", {
#     vnv_tbl <- ...
#   })
# Allar breytur sem verða til í kóðablokkinni eru færðar í umhverfið sem
# kallar á run_step() - en AÐEINS ef öll blokkin keyrir án villu.
run_step <- function(name, code) {
  target <- parent.frame()
  env <- new.env(parent = target)
  ok <- tryCatch(
    {
      eval(substitute(code), env)
      TRUE
    },
    error = function(e) {
      log_event("VILLA", name, conditionMessage(e))
      message("\n!!! VILLA í kafla '", name, "': ", conditionMessage(e), "\n")
      FALSE
    }
  )
  if (ok) {
    for (nm in ls(env, all.names = TRUE)) assign(nm, get(nm, envir = env), envir = target)
  }
  invisible(ok)
}


# 3.0.0 VISTUN ----

# `spec` er nafngreindur strengjavektor: lykill í .rds-skránni = heiti
# breytunnar sem á að fara þangað. Vanti breytuna eða sé hún tóm er tekin
# taflan undir sama lykli úr `previous_path` (síðustu útgáfu skrárinnar).
collect_outputs <- function(spec, previous_path, envir = parent.frame()) {
  previous <- tryCatch(
    if (file.exists(previous_path)) read_rds(previous_path) else list(),
    error = function(e) list()
  )
  imap(spec, \(obj, key) {
    x <- get0(obj, envir = envir, mode = "list")
    problem <- if (is.null(x)) "varð ekki til" else check_shape(x)
    old <- previous[[key]]
    if (is.null(problem)) {
      if (is.data.frame(old) && !identical(names(old), names(x))) {
        log_event("ATH", key, paste0(
          "aðrir stuðlar en síðast: ", paste(names(x), collapse = ", "),
          " (áður ", paste(names(old), collapse = ", "), ")"
        ))
      }
      return(x)
    }
    if (!is.null(old)) {
      log_event("ELDRI", key, paste0("'", obj, "' ", problem, " - nota töflu úr síðustu keyrslu"))
      return(old)
    }
    log_event("VANTAR", key, paste0("'", obj, "' ", problem, " og engin eldri útgáfa til - tóm tafla"))
    tibble()
  })
}

safe_write_rds <- function(x, path) {
  tryCatch(
    {
      write_rds(x, path)
      message("Vistaði ", path)
    },
    error = function(e) {
      log_event("VILLA", path, paste("gat ekki vistað:", conditionMessage(e)))
      message("\n!!! Gat ekki vistað ", path, ": ", conditionMessage(e), "\n")
    }
  )
}


# 4.0.0 YFIRLIT ----

print_run_summary <- function() {
  events <- bind_rows(keyrsla_log$events)
  problems <- if (nrow(events) > 0) filter(events, level != "OK") else events
  cat("\n==============================================================\n")
  if (nrow(problems) == 0) {
    cat("KEYRSLA: allt gekk upp.\n")
  } else {
    cat("KEYRSLA: ", nrow(problems), " atriði fóru úrskeiðis:\n\n", sep = "")
    for (i in seq_len(nrow(problems))) {
      cat(sprintf("  [%s] %s: %s\n", problems$level[i], problems$what[i], problems$msg[i]))
    }
  }
  cat("==============================================================\n\n")
  invisible(problems)
}
