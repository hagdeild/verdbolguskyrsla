# Hvað er í hverjum flokki? ----
#
# Býr til textana sem birtast þegar bent er á flokk á mælaborðinu. index.qmd
# skrifar þá í síðuna sem JSON og assets/dashboard.js tengir þá við raðir í
# töflum, skýringar og línur EFTIR HEITI. Flokkur sem á sér enga skýringu hér
# virkar eins og áður, án ábendingar.
#
#   Undirliðir neysluverðs   verða til sjálfkrafa úr data_ls$innihald_flokka
#                            (kafli 12.1.0 í data_preparation.R)
#   Samsettar vísitölur      (án húsnæðis, kjarnavísitölur o.fl.) eru
#                            skrifaðar í höndunum í kafla 2.0.0
#
# Þýði sama heiti annað á einni síðu en öðrum er síðan sett fremst í lykilinn:
# "hicp/Matur" gildir aðeins á síðunni {#hicp}.
#
# Reitir skýringar:
#   titill   fyrirsögn
#   texti    ein til tvær setningar
#   haus     fyrirsögn listans, t.d. "Tekið út"
#   lidir    listi af list(heiti, vaegi, breyting, undir)
#   nedst    lína neðst
#   timi     "2026-12": á línuriti birtist skýringin aðeins í þeim mánuði

# 1.0.0 UNDIRLIÐIR NEYSLUVERÐS ----

hreinsa_heiti <- function(x) stringr::str_replace_all(x, ",(?=\\p{L})", ", ")

lidalisti <- function(t, undir = NULL) {
  lapply(seq_len(nrow(t)), function(i) list(
    heiti = t$flokkur[i], vaegi = pct(t$vaegi[i], 2), breyting = pct(t$infl_12m[i]),
    undir = if (!is.null(undir)) undir[[i]]
  ))
}

# Beinir undirflokkar: enginn birtur flokkur er á milli þeirra og `k`
undirflokkar_af <- function(tre, k) {
  t <- tre[startsWith(tre$kodi, k) & tre$kodi != k, ]
  millilidur <- vapply(t$kodi, function(x) any(startsWith(x, t$kodi) & t$kodi != x), logical(1))
  t[!millilidur, ] |> dplyr::arrange(dplyr::desc(vaegi))
}

# Hagstofan birtir ekki alla undirflokka. Er munurinn meiri en sléttun skýrir?
obirt <- function(vaegi, undir) {
  munur <- vaegi - sum(undir$vaegi)
  if (munur > 0.00005 * (nrow(undir) + 1) + 1e-9) munur else 0
}

skyring_undirlidar <- function(tre, k) {
  r <- tre[tre$kodi == k, ]
  undir <- undirflokkar_af(tre, k)
  # "052 Vefnaðarvörur fyrir heimili" -> "0521 Vefnaðarvörur fyrir heimili"
  while (nrow(undir) == 1 && undir$flokkur == r$flokkur) undir <- undirflokkar_af(tre, undir$kodi)

  yfir <- tre[startsWith(k, tre$kodi) & tre$kodi != k, ]
  yfir <- yfir$flokkur[order(nchar(yfir$kodi))]
  ut <- list(
    titill = r$flokkur,
    nedst = paste0(
      "Vægi í neyslukörfunni í ", man_ar(r$date), ": ", pct(r$vaegi, 2),
      if (nrow(undir) == 0 && length(yfir) > 0) paste0(". Hluti af: ", paste(unique(yfir), collapse = " › "))
    )
  )
  if (nrow(undir) == 0) return(ut)

  # Næsta stig fyrir neðan er aðeins sýnt þegar listinn er stuttur
  dypra <- lapply(undir$kodi, function(x) {
    u <- undirflokkar_af(tre, x)
    if (nrow(undir) > 5 || nrow(u) == 0 || identical(u$flokkur, undir$flokkur[undir$kodi == x])) return(NULL)
    paste0(if (obirt(undir$vaegi[undir$kodi == x], u) > 0) "m.a. ", paste(u$flokkur, collapse = " · "))
  })
  ut$haus <- "Í flokknum"
  ut$lidir <- lidalisti(undir, dypra)
  annad <- obirt(r$vaegi, undir)
  if (annad > 0) {
    ut$lidir <- c(ut$lidir, list(list(heiti = "Annað, ekki birt sérstaklega", vaegi = pct(annad, 2), breyting = "")))
  }
  ut
}

# Stærstu liðir í hverju hækkunarbili á síðunni "Umfang verðhækkana". Bilin eru
# þau sömu og í kafla 13.2.0 í data_preparation.R.
skyringar_umfangs <- function(tre, fj = 6) {
  botn <- tre |>
    dplyr::filter(!is.na(infl_12m), !vapply(kodi, function(x) any(startsWith(tre$kodi, x) & tre$kodi != x), logical(1))) |>
    dplyr::mutate(bil = dplyr::case_when(
      infl_12m < 0 ~ "Verðlækkun", infl_12m < 0.025 ~ "0-2,5%", infl_12m < 0.05 ~ "2,5-5%",
      infl_12m < 0.075 ~ "5-7,5%", infl_12m < 0.1 ~ "7,5%-10%", TRUE ~ "Meira en 10%"
    )) |>
    dplyr::arrange(dplyr::desc(vaegi))
  lapply(split(botn, botn$bil), function(t) list(
    titill = t$bil[1],
    haus = paste("Stærstu liðir í", man_ar(t$date[1])),
    lidir = lidalisti(utils::head(t, fj)),
    nedst = if (nrow(t) > fj) paste("Alls", nrow(t), "liðir á þessu bili"),
    timi = format(t$date[1], "%Y-%m")
  ))
}

# 2.0.0 SAMSETTAR VÍSITÖLUR ----
#
# Heimildir:
#   án húsnæðis, reiknuð húsaleiga, samræmd vísitala:
#     https://hagstofa.is/utgafur/spurt-og-svarad/visitala-neysluverds/
#   kjarnavísitölur: heiti þeirra í töflunni VIS01101 hjá Hagstofunni
#   keypt oft: listi Eurostat (FROOPP), sjá kafla 5.0.0 í data_preparation.R
#   HICP-flokkar: heiti þeirra í töflunni prc_hicp_minr hjá Eurostat
#
# "Opinber þjónusta" á sér viljandi enga skýringu: ekki fannst birt skilgreining
# á því hvaða liðir teljast til hennar.
skyringar_samsettar <- function(tre) {
  velja <- function(k) tre[match(k, tre$kodi), ] |> dplyr::filter(!is.na(kodi))
  hus <- velja(c("042", "041", "044", "043"))
  orka_matur <- velja(c("01", "0722", "045"))
  # Línuritin ná aftur í tímann en vægi og breyting eru úr nýjasta mánuði
  midast_vid <- paste0("Vægi og verðbreyting miðast við ", man_ar(max(tre$date)), ".")

  list(
    "Verðbólga án húsnæðis" = list(
      titill = "Verðbólga án húsnæðis",
      texti = paste0("Vísitala neysluverðs án fjögurra húsnæðisliða sem vega samtals ", pct(sum(hus$vaegi)),
                     " af neyslukörfunni. Rafmagn og hiti eru áfram með."),
      haus = "Tekið út", lidir = lidalisti(hus), nedst = midast_vid
    ),

    "Kjarnavísitala 1" = list(
      titill = "Kjarnavísitala 1",
      texti = "Vísitala neysluverðs án búvöru, grænmetis, ávaxta og bensíns."
    ),
    "Kjarnavísitala 2" = list(
      titill = "Kjarnavísitala 2",
      texti = "Vísitala neysluverðs án búvöru, grænmetis, ávaxta, bensíns og opinberrar þjónustu."
    ),
    "Kjarnavísitala 4" = list(
      titill = "Kjarnavísitala 4",
      texti = "Vísitala neysluverðs án búvöru, grænmetis, ávaxta, bensíns, opinberrar þjónustu og reiknaðrar húsaleigu."
    ),
    "Kjarnavísitala 5" = list(
      titill = "Kjarnavísitala 5",
      texti = "Vísitala neysluverðs án orku og matvöru.",
      haus = "Tekið út", lidir = lidalisti(orka_matur), nedst = midast_vid
    ),

    "Keypt oft" = list(
      titill = "Keypt oft",
      texti = "Vörur og þjónusta sem heimili kaupa oft og greiða beint úr eigin vasa, samkvæmt lista Eurostat: matur og drykkir, áfengi og tóbak, eldsneyti og veggjöld, veitingahús og mötuneyti, lyf, hreinlætis- og snyrtivörur, hársnyrting, gæludýravörur, bækur og ritföng, bíó og leikhús, happdrætti, strætó og póstur."
    ),
    "Keypt sjaldan" = list(
      titill = "Keypt sjaldan",
      texti = "Allt sem er ekki á lista Eurostat yfir það sem oft er keypt, m.a. húsaleiga, rafmagn og hiti, bílar, fatnaður, húsgögn og heimilistæki, flug og pakkaferðir, tryggingar, menntun, sími og net."
    ),

    "Innlendar vörur" = list(
      titill = "Innlendar vörur", texti = "Innlendur matur og drykkir ásamt öðrum innlendum vörum. Þjónusta er ekki með."
    ),
    "Innfluttar vörur" = list(
      titill = "Innfluttar vörur", texti = "Innfluttur matur og drykkir ásamt öðrum innfluttum vörum. Þjónusta er ekki með."
    ),
    "Innlendar og innfluttar" = list(
      titill = "Innlendar og innfluttar",
      texti = "Vörur í blönduðum flokkum, þ.e. flokkum sem innihalda bæði innlendar og innfluttar vörur."
    ),
    "Vörur án orku og matvöru" = list(
      titill = "Vörur án orku og matvöru",
      texti = "Allar vörur nema matur og óáfengir drykkir, eldsneyti, rafmagn og hiti. Þjónusta er ekki með."
    ),
    "Ferðaþjónusta, húsnæði og önnur þjónusta" = list(
      titill = "Ferðaþjónusta, húsnæði og önnur þjónusta",
      texti = "Öll þjónusta nema opinber þjónusta. Húsnæði er greidd og reiknuð húsaleiga."
    ),
    "Búvörur" = list(titill = "Búvörur", texti = "Einkum kjöt, mjólkurvörur og egg."),

    "Innlendur matur og drykkir" = list(
      titill = "Innlendur matur og drykkir", texti = "Flokkar matar og drykkja sem teljast innlendir."
    ),
    "Innfluttur matur og drykkir" = list(
      titill = "Innfluttur matur og drykkir", texti = "Flokkar matar og drykkja sem teljast innfluttir."
    ),
    "Matur og drykkir í blönduðum flokkum" = list(
      titill = "Matur og drykkir í blönduðum flokkum",
      texti = "Flokkar sem innihalda bæði innlendan og innfluttan mat og drykki."
    ),
    "Dagvörur" = list(
      titill = "Dagvörur", texti = "Einkum matur og óáfengir drykkir, ásamt öðrum vörum til daglegra nota."
    ),

    "hicp/ESB" = list(titill = "ESB", texti = "Vegið meðaltal allra 27 aðildarríkja Evrópusambandsins, ekki aðeins evrusvæðisins."),
    "hicp/Matur" = list(
      titill = "Matur í samræmdri vísitölu",
      texti = "Matur og drykkir að meðtöldu áfengi og tóbaki. Flokkurinn er því víðari en „Matur“ í vísitölu neysluverðs."
    ),
    "hicp/Vörur" = list(titill = "Vörur", texti = "Allt í samræmdu vísitölunni nema þjónusta, þ.m.t. matur og orka."),
    "hicp/Þjónusta" = list(
      titill = "Þjónusta", texti = "Allt í samræmdu vísitölunni nema vörur. Greidd húsaleiga er með en ekki reiknuð."
    ),
    "hicp/Verðbólga án orkugjafa" = list(
      titill = "Verðbólga án orkugjafa", texti = "Öll samræmda vísitalan nema orka, þ.e. eldsneyti, rafmagn og hiti."
    ),

    "Gengisvísitala" = list(
      titill = "Gengisvísitala", texti = "Vegið meðaltal af gengi krónunnar gagnvart gjaldmiðlum helstu viðskiptalanda."
    )
  )
}

# 3.0.0 SETT SAMAN ----

# Skilar <script>-merki með öllum skýringum. `tre` er data_ls$innihald_flokka.
flokkaskyringar <- function(tre) {
  tre <- dplyr::mutate(tre, flokkur = hreinsa_heiti(flokkur)) |> dplyr::arrange(nchar(kodi), kodi)
  # Sama heiti á fleiri en einu stigi: efsta stigið gildir
  kodar <- tre$kodi[!duplicated(tre$flokkur)]
  lidir <- stats::setNames(lapply(kodar, function(k) skyring_undirlidar(tre, k)), tre$flokkur[match(kodar, tre$kodi)])

  leiga <- c(
    "Greidd húsaleiga" = "Leiga sem leigjendur greiða, metin út frá leigusamningum.",
    "Reiknuð húsaleiga" = "Mat á kostnaði við að búa í eigin húsnæði. Miðað er við leigu á sambærilegu húsnæði en engin greiðsla fer fram."
  )
  for (n in intersect(names(leiga), names(lidir))) lidir[[n]]$texti <- leiga[[n]]

  allt <- utils::modifyList(lidir, c(skyringar_samsettar(tre), skyringar_umfangs(tre)))
  json <- jsonlite::toJSON(allt, auto_unbox = TRUE, null = "null")
  tags$script(type = "application/json", id = "flokkaskyringar", HTML(gsub("<", "\\u003c", json, fixed = TRUE)))
}
