# Útlitseiningar mælaborðsins ----
#
# index.qmd les þessa skrá og notar föllin hér til að búa til kort, línurit og
# töflur. Hér er ekkert reiknað og engin gögn sótt - aðeins framsetning.
#
# Helstu föll:
#   kort()          rammi utan um mynd eða töflu: titill, skýring, heimild
#   vixlkort()      kort með hnöppum sem skipta á milli útgáfa (t.d. 12 mán./1 mán.)
#   linurit()       línurit úr löngu gagnasniði
#   sulutafla()     tafla með láréttum súlum
#   hitatafla()     tafla með lituðum reitum, flokkar x mánuðir
#   lykiltala()     stór tala með breytingu og smálínuriti
#   inngangur()     setningin undir fyrirsögn síðu
#
# Aðeins eru notaðir pakkar sem eru þegar uppsettir í Dockerfile OG í
# dashboard-portal (tidyverse, plotly, htmltools). Nýjum pakka þarf að bæta við
# á báðum stöðum.

library(htmltools)

# 1.0.0 LITIR ----

# Röðin skiptir máli: hún er valin svo aðliggjandi litir aðgreinist einnig hjá
# litblindum. Bætið ekki við 7. litnum - notið frekar töflu eða fleiri myndir.
litir <- c("#1f5fa8", "#dd7a1f", "#17a08a", "#a8326e", "#6f8fd6", "#a07a00")

lit_haekkun  <- "#c25a3c"  # verðhækkun
lit_laekkun  <- "#17a08a"  # verðlækkun
lit_aherslu  <- "#1f5fa8"
lit_dauft    <- "#b9c6d6"
lit_texti    <- "#1b2733"
lit_texti2   <- "#5b6876"
lit_grind    <- "#e6eaef"
lit_vidmid   <- "#5b6876"

# Umfang hækkana: lækkun hefur sinn lit, hækkanir dökkna eftir því sem þær eru meiri
litir_umfang <- c(
  "Verðlækkun"   = "#58aa9d",
  "0-2,5%"       = "#f7e4d0",
  "2,5-5%"       = "#f0be95",
  "5-7,5%"       = "#df8f60",
  "7,5%-10%"     = "#c25a3c",
  "Meira en 10%" = "#872c20"
)

letur <- "'IBM Plex Sans', 'Segoe UI', system-ui, sans-serif"

# 2.0.0 TÖLUR OG DAGSETNINGAR ----

manudir <- c("janúar", "febrúar", "mars", "apríl", "maí", "júní", "júlí",
             "ágúst", "september", "október", "nóvember", "desember")
manudir_stutt <- c("jan.", "feb.", "mars", "apr.", "maí", "júní", "júlí",
                   "ág.", "sept.", "okt.", "nóv.", "des.")

manudur_nafn <- function(d) manudir[lubridate::month(d)]
man_ar       <- function(d) paste(manudur_nafn(d), lubridate::year(d))
arsfj        <- function(d) paste0(lubridate::quarter(d), ". ársfj. ", lubridate::year(d))
man_ar_stutt <- function(d) paste(manudir_stutt[lubridate::month(d)], lubridate::year(d))

# Íslenskt talnasnið: 1.234,5 og réttnefnt mínusmerki
tala <- function(x, stafir = 1) {
  ut <- formatC(abs(x), format = "f", digits = stafir, big.mark = ".", decimal.mark = ",")
  minus <- !is.na(x) & round(x, stafir) < 0
  ifelse(is.na(x), "–", paste0(ifelse(minus, "\u2212", ""), ut))
}
# Hlutfall (0.051) sem prósenta ("5,1%")
pct <- function(x, stafir = 1) ifelse(is.na(x), "–", paste0(tala(x * 100, stafir), "%"))
# Hlutfall sem prósentustig án merkis ("5,1")
pst <- function(x, stafir = 1) tala(x * 100, stafir)

# 3.0.0 KORT OG TEXTI ----

# Forsetningin "Í" má ekki standa ein í línulok
inngangur <- function(texti) tags$p(class = "inngangur", gsub("(^|\\s)Í ", "\\1Í\u00a0", texti))

skyringar <- function(tafla) {
  if (is.null(tafla) || nrow(tafla) < 1) return(NULL)
  tags$ul(
    class = "skyring",
    lapply(seq_len(nrow(tafla)), function(i) {
      tags$li(
        tags$button(
          type = "button", `data-rod` = tafla$nafn[i], `aria-pressed` = "true",
          title = "Smelltu til að fela eða sýna",
          tags$span(class = paste0("lykill ", tafla$form[i]),
                    style = paste0("--litur:", tafla$litur[i])),
          tags$span(tafla$nafn[i]),
          if (!is.na(tafla$gildi[i])) tags$b(tafla$gildi[i])
        )
      )
    })
  )
}

skyringartafla <- function(nafn, litur, gildi = NA_character_, form = "lina") {
  tibble::tibble(nafn = nafn, litur = unname(litur), gildi = gildi, form = form)
}

# `...` tekur við einni eða fleiri myndum/töflum.
kort <- function(titill, ..., undir = NULL, heimild = NULL, athugasemd = NULL, class = NULL) {
  efni <- list(...)
  skyr <- NULL
  for (e in efni) if (is.null(skyr)) skyr <- attr(e, "skyring", exact = TRUE)
  tags$figure(
    class = paste(c("kort", class), collapse = " "),
    tags$div(
      class = "kort-haus",
      tags$div(
        tags$h3(titill),
        if (!is.null(undir)) tags$p(class = "undir", undir)
      ),
      tags$div(class = "takkar")
    ),
    skyringar(skyr),
    tags$div(class = "kort-efni", efni),
    if (!is.null(athugasemd)) tags$p(class = "athugasemd", athugasemd),
    if (!is.null(heimild)) tags$figcaption(paste0("Heimild: ", heimild))
  )
}

# Kort með einum eða fleiri valhnöppum.
#   val:    nefndur listi, t.d. list(timabil = c("12 mánuðir", "1 mánuður"))
#   spjold: listi af list(lykill = c("12 mánuðir", ...), efni = <tafla/mynd>)
vixlkort <- function(titill, val, spjold, undir = NULL, heimild = NULL,
                     auka = NULL, class = NULL) {
  stjorn <- lapply(names(val), function(nafn) {
    tags$div(
      class = "veljari", role = "group", `aria-label` = nafn,
      lapply(seq_along(val[[nafn]]), function(i) {
        tags$button(type = "button", `data-gildi` = val[[nafn]][i],
                    `aria-pressed` = if (i == 1) "true" else "false", val[[nafn]][i])
      })
    )
  })
  fyrsti <- paste(vapply(val, `[`, character(1), 1), collapse = "|")
  innihald <- lapply(spjold, function(s) {
    lykill <- paste(s$lykill, collapse = "|")
    tags$div(class = "spjald", `data-lykill` = lykill,
             hidden = if (lykill == fyrsti) NULL else NA, s$efni)
  })
  kort(titill, tags$div(class = "stjorn", stjorn, auka), innihald,
       undir = undir, heimild = heimild, class = paste(c("vixlkort", class), collapse = " "))
}

# 4.0.0 LYKILTÖLUR ----

smalina <- function(x, breidd = 120, haed = 34) {
  x <- x[!is.na(x)]
  if (length(x) < 2) return(NULL)
  bil <- diff(range(x)); if (bil == 0) bil <- 1
  px <- round(seq(3, breidd - 5, length.out = length(x)), 1)
  py <- round(haed - 5 - (x - min(x)) / bil * (haed - 10), 1)
  HTML(sprintf(
    '<svg class="smalina" viewBox="0 0 %d %d" width="%d" height="%d" aria-hidden="true"><polyline points="%s"/><circle cx="%s" cy="%s" r="3.5"/></svg>',
    breidd, haed, breidd, haed, paste(px, py, sep = ",", collapse = " "),
    px[length(px)], py[length(py)]
  ))
}

# stefna: jákvæð = verðbólga eykst (rautt), neikvæð = minnkar (grænt)
lykiltala <- function(heiti, gildi, breyting = NULL, stefna = 0, rod = NULL,
                      merki = NULL, class = NULL) {
  att <- if (is.na(stefna) || stefna == 0) "obreytt" else if (stefna > 0) "upp" else "nidur"
  tags$div(
    class = paste(c("lykiltala", class), collapse = " "),
    tags$div(class = "heiti", heiti, if (!is.null(merki)) tags$span(class = "merki", merki)),
    tags$div(class = "tala", gildi),
    if (!is.null(breyting)) {
      tags$div(class = paste("breyting", att),
               tags$span(class = "or", `aria-hidden` = "true",
                         switch(att, upp = "\u2191", nidur = "\u2193", "")),
               breyting)
    },
    if (!is.null(rod)) smalina(rod)
  )
}
lykiltolur <- function(...) tags$div(class = "lykiltolur", ...)

# 5.0.0 LÍNURIT OG ÖNNUR PLOTLY-RIT ----

vr_layout <- function(p, snid = "pct", stafir = 0, hovermode = "x unified", ...) {
  as_y <- list(
    title = list(text = ""), gridcolor = lit_grind, zeroline = TRUE,
    zerolinecolor = "#9aa6b2", zerolinewidth = 1, automargin = TRUE,
    tickformat = if (snid == "pct") paste0(".", stafir, "%") else ",.0f",
    ticks = "", fixedrange = TRUE
  )
  as_x <- list(title = list(text = ""), showgrid = FALSE, zeroline = FALSE,
               linecolor = "#c3ccd6", ticks = "outside", ticklen = 4,
               tickcolor = "#c3ccd6", automargin = TRUE, hoverformat = "%B %Y",
               spikecolor = "#9aa6b2", spikethickness = 1, spikedash = "solid", fixedrange = TRUE)
  auka <- list(...)
  if (!is.null(auka$yaxis)) { as_y <- utils::modifyList(as_y, auka$yaxis); auka$yaxis <- NULL }
  if (!is.null(auka$xaxis)) { as_x <- utils::modifyList(as_x, auka$xaxis); auka$xaxis <- NULL }
  grunnur <- list(
    p,
    font = list(family = letur, size = 13, color = lit_texti2),
    paper_bgcolor = "rgba(0,0,0,0)", plot_bgcolor = "rgba(0,0,0,0)",
    margin = list(l = 8, r = 12, t = 10, b = 8),
    showlegend = FALSE, hovermode = hovermode, separators = ",.",
    hoverlabel = list(bgcolor = "#ffffff", bordercolor = "#c3ccd6",
                      font = list(family = letur, size = 13, color = lit_texti)),
    xaxis = as_x, yaxis = as_y
  )
  p <- do.call(plotly::layout, utils::modifyList(grunnur, auka))
  p <- plotly::config(p, displayModeBar = FALSE, responsive = TRUE)
  # Íslenska er ekki meðal tungumála sem plotly-pakkinn fylgir með; dashboard.js
  # skráir hana. Því er locale sett beint í stað config(locale = ).
  p$x$config$locale <- "is"
  p
}

# Bætir við tómum mánuðum svo línan slitni þar sem mælingar vantar í stað þess
# að brúa bilið. Gat í línu þýðir því að mánuði vantar í gögnin sjálf - oftast
# af því að fyrirspurn í data_preparation.R skilar ekki öllum mánuðum.
fylla_manudi <- function(d) {
  d |>
    dplyr::group_by(hopur) |>
    tidyr::complete(dags = seq(min(dags), max(dags), by = "month")) |>
    dplyr::ungroup()
}

linurit <- function(data, x, y, hopur, rodun = NULL, litaval = NULL, strik = NULL,
                    snid = "pct", stafir = 1, haed = 330, manadarlega = TRUE,
                    punktar = FALSE, breidd = NULL, ...) {
  d <- data |>
    dplyr::ungroup() |>
    dplyr::transmute(dags = as.Date({{ x }}), gildi = {{ y }}, hopur = as.character({{ hopur }})) |>
    dplyr::filter(!is.na(gildi))
  stopifnot(nrow(d) > 0)
  if (is.null(rodun)) rodun <- unique(d$hopur)
  rodun <- rodun[rodun %in% d$hopur]
  if (is.null(litaval)) litaval <- setNames(litir[seq_along(rodun)], rodun)
  if (manadarlega) d <- fylla_manudi(d)

  p <- plotly::plot_ly(height = haed)
  gildi <- character()
  # Fyrsta röðin er teiknuð síðast svo hún liggi ofan á hinum
  for (h in rev(rodun)) {
    dh <- d |> dplyr::filter(hopur == h) |> dplyr::arrange(dags)
    p <- plotly::add_trace(
      # Vigrar en ekki ~formúlur: eldri plotly (í dashboard-portal) metur formúlur
      # í umhverfi fallsins og rekst þá á ómetnu dálkaheitin x og y.
      p, x = dh$dags, y = dh$gildi, name = h, type = "scatter",
      mode = if (punktar) "lines+markers" else "lines", connectgaps = FALSE,
      line = list(color = litaval[[h]], width = if (!is.null(breidd) && h %in% names(breidd)) breidd[[h]] else 2.25,
                  dash = if (!is.null(strik) && h %in% names(strik)) strik[[h]] else "solid"),
      marker = if (punktar) list(color = litaval[[h]], size = 6) else NULL,
      hovertemplate = paste0("%{y:", if (snid == "pct") paste0(".", max(stafir, 1), "%") else ",.1f",
                             "}<extra>", h, "</extra>")
    )
  }
  for (h in rodun) {
    sidast <- d |> dplyr::filter(hopur == h, !is.na(gildi)) |> dplyr::slice_max(dags, n = 1)
    gildi <- c(gildi, if (snid == "pct") pct(sidast$gildi[1], stafir) else tala(sidast$gildi[1], stafir))
  }
  p <- vr_layout(p, snid = snid, ...)
  attr(p, "skyring") <- skyringartafla(rodun, litaval[rodun], gildi)
  p
}

# Lóðrétt strik með skýringu, til að nota í layout(shapes =, annotations =)
lodrett_strik <- function(dags) {
  list(type = "line", x0 = dags, x1 = dags, y0 = 0, y1 = 1, yref = "paper",
       line = list(color = "#9aa6b2", width = 1, dash = "dot"))
}
athugun <- function(x, y, texti, ...) {
  utils::modifyList(
    list(x = x, y = y, text = texti, showarrow = FALSE, xanchor = "left", yanchor = "top",
         align = "left", font = list(size = 12, color = lit_texti2)),
    list(...)
  )
}

# 6.0.0 TÖFLUR ----

# Tafla með láréttum súlum út frá sameiginlegri núlllínu.
#   dalkar:  nefndur listi af textadálkum hægra megin við súluna. Allir nema sá
#            fyrsti fá flokkinn "auka" svo hægt sé að fela þá (sjá dashboard.js)
#   vidmid:  viðmiðunarlína (t.d. heildarverðbólga)
#   hamark:  súlur lengri en þetta eru klipptar og merktar sem slíkar
sulutafla <- function(heiti, gildi, dalkar, vidmid = NULL, vidmid_texti = NULL,
                      hamark = NULL, kvardi = NULL, aherslurod = NULL,
                      litur = NULL, fyrirsogn = "Undirliður", samtals = NULL) {
  stopifnot(length(heiti) == length(gildi), length(gildi) > 0)
  heiti <- stringr::str_replace_all(heiti, ",(?=\\p{L})", ", ")  # "Húsgögn,innan..." í gögnunum
  synt <- if (is.null(hamark)) gildi else pmin(gildi, hamark)
  bil <- range(c(0, if (is.null(kvardi)) synt else kvardi, vidmid), na.rm = TRUE)
  if (diff(bil) == 0) bil[2] <- 1
  stadur <- function(v) round((v - bil[1]) / diff(bil) * 100, 2)
  null <- stadur(0)

  linur <- lapply(seq_along(gildi), function(i) {
    v <- synt[i]
    sula <- NULL
    if (!is.na(v) && v != 0) {
      sula <- tags$i(
        class = paste(c(if (v < 0) "neg" else "pos", if (gildi[i] > v) "klippt"), collapse = " "),
        style = sprintf("left:%s%%;width:%s%%;--litur:%s", min(null, stadur(v)),
                        round(abs(stadur(v) - null), 2),
                        if (!is.null(litur)) rep(litur, length.out = length(gildi))[i]
                        else if (v < 0) lit_laekkun else lit_haekkun)
      )
    }
    tags$tr(
      class = if (!is.null(aherslurod) && heiti[i] %in% aherslurod) "ahersla",
      tags$th(scope = "row", heiti[i]),
      tags$td(class = "sula", tags$div(
        class = "spor",
        tags$span(class = "null", style = paste0("left:", null, "%")),
        sula,
        if (!is.null(vidmid)) tags$span(class = "vidmid", style = paste0("left:", stadur(vidmid), "%"))
      )),
      lapply(names(dalkar), function(n) {
        tags$td(class = if (n == names(dalkar)[1]) "tala" else "tala auka", dalkar[[n]][i])
      })
    )
  })

  tags$table(
    class = "sulutafla",
    tags$thead(tags$tr(
      tags$th(scope = "col", fyrirsogn),
      tags$th(scope = "col", class = "sula",
              if (!is.null(vidmid_texti)) tags$span(class = "vidmidstexti", vidmid_texti)),
      lapply(names(dalkar), function(n) {
        tags$th(scope = "col", class = if (n == names(dalkar)[1]) "tala" else "tala auka", n)
      })
    )),
    tags$tbody(linur),
    if (!is.null(samtals)) {
      tags$tfoot(tags$tr(tags$th(scope = "row", samtals$heiti), tags$td(class = "sula"),
                         tags$td(class = "tala", samtals$gildi),
                         lapply(seq_along(dalkar)[-1], function(i) tags$td(class = "tala auka"))))
    }
  )
}

blanda <- function(v, hamark = 0.12) {
  # Hvítt við núll, dekkra eftir því sem breytingin er meiri
  vapply(v, function(x) {
    if (is.na(x)) return("transparent")
    t <- min(abs(x) / hamark, 1) * 0.75
    skotmark <- grDevices::col2rgb(if (x >= 0) lit_haekkun else lit_laekkun)[, 1]
    k <- round(255 + (skotmark - 255) * t)
    sprintf("rgb(%d,%d,%d)", k[1], k[2], k[3])
  }, character(1))
}

# Flokkar í línum, síðustu mánuðir í dálkum, gildi lituð eftir stærð.
hitatafla <- function(data, flokkur, dags, gildi, manudir_fj = 7, stafir = 1,
                      fyrirsogn = "Flokkur") {
  d <- data |>
    dplyr::ungroup() |>
    dplyr::transmute(flokkur = as.character({{ flokkur }}), dags = as.Date({{ dags }}), gildi = {{ gildi }}) |>
    dplyr::filter(!is.na(gildi))
  dagar <- tail(sort(unique(d$dags)), manudir_fj)
  d <- dplyr::filter(d, dags %in% dagar)
  sidast <- max(dagar)
  rod <- d |> dplyr::filter(dags == sidast) |> dplyr::arrange(dplyr::desc(gildi)) |> dplyr::pull(flokkur)
  rod <- c(rod, setdiff(unique(d$flokkur), rod))

  tags$div(class = "skrun", tags$table(
    class = "hitatafla",
    tags$thead(tags$tr(
      tags$th(scope = "col", fyrirsogn),
      lapply(seq_along(dagar), function(i) tags$th(
        scope = "col", manudir_stutt[lubridate::month(dagar[i])], " ", tags$span(lubridate::year(dagar[i]))
      ))
    )),
    tags$tbody(lapply(rod, function(f) {
      v <- d$gildi[d$flokkur == f][match(dagar, d$dags[d$flokkur == f])]
      tags$tr(
        tags$th(scope = "row", f),
        lapply(seq_along(v), function(i) {
          tags$td(style = paste0("background:", blanda(v[i])), pct(v[i], stafir))
        })
      )
    }))
  ))
}
