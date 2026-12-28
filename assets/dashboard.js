// Hegðun mælaborðsins: valmynd og síður, valhnappar í kortum, skýringar og
// niðurhal. Engin gögn eru hér - allt efni kemur úr index.qmd.
//
// ATH: dashboard-portal leitar að lokamerki body-tagsins í index.html til að
// setja inn "Heim"-hnappinn. Skrifið það merki hvergi í þessa skrá.
(function () {
  "use strict";

  // ── Íslenskt snið í plotly ────────────────────────────────────────────────
  if (window.Plotly && Plotly.register) {
    Plotly.register({
      moduleType: "locale",
      name: "is",
      dictionary: {},
      format: {
        days: ["sunnudagur", "mánudagur", "þriðjudagur", "miðvikudagur", "fimmtudagur", "föstudagur", "laugardagur"],
        shortDays: ["sun.", "mán.", "þri.", "mið.", "fim.", "fös.", "lau."],
        months: ["janúar", "febrúar", "mars", "apríl", "maí", "júní", "júlí", "ágúst", "september", "október", "nóvember", "desember"],
        shortMonths: ["jan.", "feb.", "mars", "apr.", "maí", "júní", "júlí", "ág.", "sept.", "okt.", "nóv.", "des."],
        date: "%d.%m.%Y",
        decimal: ",",
        thousands: "."
      }
    });
  }

  function alla(sel, rot) { return Array.prototype.slice.call((rot || document).querySelectorAll(sel)); }

  function adlagaMyndir(rot) {
    if (!window.Plotly) return;
    alla(".js-plotly-plot", rot).forEach(function (gd) {
      if (gd.offsetParent !== null) Plotly.Plots.resize(gd);
    });
  }

  // Á mjóum skjá komast ekki allir mánuðir fyrir: byrja á þeim nýjasta.
  function skrunaAdNyjasta(rot) {
    alla(".skrun", rot).forEach(function (s) {
      if (s.querySelector(".hitatafla")) s.scrollLeft = s.scrollWidth;
    });
  }

  // ── Síður og valmynd ──────────────────────────────────────────────────────
  // Hver "# Fyrirsögn {#audkenni data-hopur="Hópur"}" í index.qmd verður síða
  // og valmyndin er smíðuð úr þeim. data-nav gefur styttra heiti í valmynd.
  var sidur = alla("section.level1");
  var nav = document.getElementById("valmynd");
  var takki = document.querySelector(".valmyndartakki");

  function smidaValmynd() {
    var hopur = null, listi = null;
    sidur.forEach(function (s) {
      var h = s.dataset.hopur || "";
      if (h !== hopur || !listi) {
        hopur = h;
        var fyrirsogn = document.createElement("p");
        fyrirsogn.textContent = h;
        listi = document.createElement("ul");
        nav.appendChild(fyrirsogn);
        nav.appendChild(listi);
      }
      var li = document.createElement("li"), a = document.createElement("a");
      a.href = "#" + s.id;
      a.textContent = s.dataset.nav || s.querySelector("h1").textContent;
      li.appendChild(a);
      listi.appendChild(li);
    });
  }

  function synaSidu() {
    var id = decodeURIComponent(location.hash.slice(1));
    var virk = sidur.filter(function (s) { return s.id === id; })[0] || sidur[0];
    if (!virk) return;
    sidur.forEach(function (s) { s.classList.toggle("virk", s === virk); });
    alla("a", nav).forEach(function (a) {
      if (a.getAttribute("href") === "#" + virk.id) a.setAttribute("aria-current", "page");
      else a.removeAttribute("aria-current");
    });
    document.title = virk.querySelector("h1").textContent + " – Verðbólguskýrsla VR";
    lokaValmynd();
    abending.hidden = true;
    window.scrollTo(0, 0);
    adlagaMyndir(virk);
    skrunaAdNyjasta(virk);
  }

  function lokaValmynd() {
    document.body.classList.remove("valmynd-opin");
    if (takki) takki.setAttribute("aria-expanded", "false");
  }

  // ── Valhnappar í kortum (.vixlkort) ───────────────────────────────────────
  function virkjaVixlkort(k) {
    function uppfaera() {
      var lykill = alla(".veljari", k).map(function (v) {
        return v.querySelector('[aria-pressed="true"]').dataset.gildi;
      }).join("|");
      alla(".spjald", k).forEach(function (s) { s.hidden = s.dataset.lykill !== lykill; });
      adlagaMyndir(k);
    }
    alla(".veljari button", k).forEach(function (b) {
      b.addEventListener("click", function () {
        alla("button", b.parentNode).forEach(function (x) { x.setAttribute("aria-pressed", String(x === b)); });
        uppfaera();
      });
    });
  }

  // ── Fela/sýna verðbreytingu undirliða; valið geymist milli heimsókna ──────
  var LYKILL = "wf-hide-change";
  function geymt() { try { return localStorage.getItem(LYKILL) === "1"; } catch (e) { return false; } }
  function virkjaBreytingahak() {
    var hok = alla("input.syna-breytingu");
    function setja(falin) {
      document.body.classList.toggle("fela-breytingu", falin);
      hok.forEach(function (h) { h.checked = !falin; });
    }
    setja(geymt());
    hok.forEach(function (h) {
      h.addEventListener("change", function () {
        setja(!h.checked);
        try { localStorage.setItem(LYKILL, h.checked ? "0" : "1"); } catch (e) { /* gildir þá bara núna */ }
      });
    });
  }

  // ── Skýringar: smellur felur eða sýnir röð ────────────────────────────────
  function virkjaSkyringar(kort) {
    alla(".skyring button", kort).forEach(function (b) {
      b.addEventListener("click", function () {
        var syna = b.getAttribute("aria-pressed") !== "true";
        b.setAttribute("aria-pressed", String(syna));
        alla(".js-plotly-plot", kort).forEach(function (gd) {
          var nr = [];
          gd.data.forEach(function (t, i) { if (t.name === b.dataset.rod) nr.push(i); });
          if (nr.length) Plotly.restyle(gd, { visible: syna }, nr);
        });
      });
    });
  }

  // ── Ábending við mús ───────────────────────────────────────────────────────
  // Innbyggð ábending plotly sækir næsta punkt hverrar raðar, líka úr öðrum
  // mánuði, og sýnir hann eins og hann eigi við þann sem bent er á. Hér birtast
  // aðeins gildi sem eiga við nákvæmlega þá dagsetningu. Sniðið er lesið úr
  // hovertemplate raðarinnar: "%{y:.1%} viðskeyti<extra>Heiti</extra>".
  var MANUDIR = ["janúar", "febrúar", "mars", "apríl", "maí", "júní", "júlí", "ágúst", "september", "október", "nóvember", "desember"];
  var abending = document.createElement("div");
  abending.className = "abending";
  abending.hidden = true;
  abending.id = "abending";
  abending.setAttribute("role", "tooltip");
  document.body.appendChild(abending);

  function nytt(tag, texti, flokkur) {
    var e = document.createElement(tag);
    if (texti) e.textContent = texti;
    if (flokkur) e.className = flokkur;
    return e;
  }
  function stadsetja(x, y) {
    var breidd = abending.offsetWidth, vinstri = x + 18;
    var haed = abending.offsetHeight, efst = Math.min(y - 20, window.innerHeight - haed - 8);
    if (vinstri + breidd > document.documentElement.clientWidth - 8) {
      vinstri = x - breidd - 18;
      if (vinstri < 8) {
        // Kemst hvorugu megin fyrir (sími): undir fingrinum, annars fyrir ofan
        vinstri = Math.max(8, Math.min(x, document.documentElement.clientWidth - breidd - 8));
        efst = y + 22 + haed < window.innerHeight ? y + 22 : y - haed - 22;
      }
    }
    abending.style.left = vinstri + "px";
    abending.style.top = Math.max(8, efst) + "px";
  }

  // ── Hvað er í flokknum? ───────────────────────────────────────────────────
  // Textarnir koma úr R/flokkaskyringar.R sem JSON og eru paraðir eftir heiti.
  // Lykillinn "sida/heiti" gengur fyrir á þeirri síðu.
  var SKYRINGAR = {};
  try { SKYRINGAR = JSON.parse(document.getElementById("flokkaskyringar").textContent); } catch (e) { /* engar skýringar */ }
  function skyringFyrir(heiti, el) {
    var sida = el.closest("section.level1"), lykill = (sida ? sida.id : "") + "/" + heiti;
    function saekja(k) { return Object.prototype.hasOwnProperty.call(SKYRINGAR, k) ? SKYRINGAR[k] : null; }
    return saekja(lykill) || saekja(heiti);
  }
  function innihald(s, lit) {
    var ut = nytt("div", "", "innihald"), titill = nytt("p");
    if (lit) { var lykill = nytt("i"); lykill.style.background = lit; titill.appendChild(lykill); }
    titill.appendChild(document.createTextNode(s.titill));
    ut.appendChild(titill);
    if (s.texti) ut.appendChild(nytt("p", s.texti, "texti"));
    if (s.lidir && s.lidir.length) {
      var tafla = nytt("table"), haus = nytt("tr"), thead = nytt("thead"), tbody = nytt("tbody");
      [s.haus, "Vægi", "12 mán."].forEach(function (h) { haus.appendChild(nytt("th", h)); });
      thead.appendChild(haus);
      s.lidir.forEach(function (l) {
        var tr = nytt("tr"), th = nytt("th", l.heiti);
        if (l.undir) th.appendChild(nytt("small", l.undir));
        tr.append(th, nytt("td", l.vaegi), nytt("td", l.breyting));
        tbody.appendChild(tr);
      });
      tafla.append(thead, tbody);
      ut.appendChild(tafla);
    }
    if (s.nedst) ut.appendChild(nytt("p", s.nedst, "nedst"));
    return ut;
  }

  // Tengir skýringu við heiti í töflu, skýringu línurits eða fyrirsögn. Í töflu
  // dugar að benda hvar sem er á röðina, líka á súluna.
  function virkjaFlokkaskyringar() {
    alla(".sulutafla tbody th, .hitatafla tbody th, .skyring button, [data-heiti] > h4").forEach(function (el) {
      var s = skyringFyrir(el.dataset.rod || el.textContent.trim(), el);
      if (!s) return;
      var svaedi = el.closest("tr") || el;
      function syna(x, y) {
        abending.textContent = "";
        abending.appendChild(innihald(s));
        if (el.dataset.rod) abending.firstChild.appendChild(nytt("p", "Smelltu til að fela eða sýna", "nedst"));
        abending.classList.add("breid");
        abending.hidden = false;
        stadsetja(x, y);
      }
      function fela() { abending.hidden = true; }
      el.classList.add("med-skyringu");
      el.setAttribute("aria-describedby", "abending");
      el.removeAttribute("title");
      if (el.tagName !== "BUTTON") el.tabIndex = 0;
      svaedi.addEventListener("mousemove", function (e) {
        if (abending.hidden || abending.eigandi !== el) { abending.eigandi = el; syna(e.clientX, e.clientY); }
        else stadsetja(e.clientX, e.clientY);
      });
      svaedi.addEventListener("mouseleave", fela);
      el.addEventListener("focus", function () {
        if (!el.matches(":focus-visible")) return;
        // Vafrinn skrunar að staknum fyrst; staðsetningin er lesin eftir það
        requestAnimationFrame(function () {
          var r = el.getBoundingClientRect();
          abending.eigandi = el;
          syna(Math.min(r.right, r.left + 260), r.top + 20);
        });
      });
      el.addEventListener("blur", fela);
    });
    document.addEventListener("keydown", function (e) { if (e.key === "Escape") abending.hidden = true; });
    window.addEventListener("scroll", function () {
      if (abending.eigandi !== document.activeElement) abending.hidden = true;
    }, { passive: true });
  }

  function erTengilina(t) { return String(t.hoverinfo).indexOf("skip") >= 0; }
  function gildiVid(v, i) { return Array.isArray(v) ? v[i] : v; }
  function snida(y, snid) {
    var m = /\.(\d+)([%f])/.exec(snid) || [0, 1, "f"], hlutfall = m[2] === "%";
    var ut = Math.abs(hlutfall ? y * 100 : y).toFixed(+m[1]).split(".");
    ut[0] = ut[0].replace(/\B(?=(\d{3})+$)/g, ".");
    return (y < 0 && /[1-9]/.test(ut.join("")) ? "\u2212" : "") + ut.join(",") + (hlutfall ? "%" : "");
  }
  function skyringarod(kort) {
    return alla(".skyring button", kort).map(function (b) { return b.dataset.rod; });
  }
  function litur(t, i) {
    if (t.type === "bar" || t.mode === "markers") return gildiVid(t.marker.color, i);
    return t.stackgroup ? t.fillcolor : t.line.color;
  }

  function virkjaAbendingu(gd) {
    var rodun = skyringarod(gd.closest(".kort")), virk = null;

    // Heiti raðarinnar sem músin er næst (í stöfluðum súlum: súlan undir henni)
    function naestaRod(linur, clientY) {
      var as = gd._fullLayout.yaxis;
      var y = as.p2d(clientY - gd.getBoundingClientRect().top - as._offset);
      if (gd._fullLayout.barmode === "stack") {
        var summa = 0;
        for (var i = 0; i < linur.length; i++) {
          summa += linur[i].y;
          if (y >= 0 && y <= summa) return linur[i];
        }
        return null;
      }
      return linur.slice().sort(function (a, b) { return Math.abs(a.y - y) - Math.abs(b.y - y); })[0];
    }

    function teikna(dags, mus) {
      var linur = [];
      gd.data.forEach(function (t) {
        if (t.visible === false || erTengilina(t)) return;
        var i = [].concat(t.x).findIndex(function (d) { return String(d).slice(0, 10) === dags; });
        if (i < 0) return;
        var y = [].concat(t.y)[i];
        var m = /%\{y:([^}]*)\}([^<]*)<extra>(.*)<\/extra>/.exec(gildiVid(t.hovertemplate, i) || "");
        if (y === null || y === undefined || y === "NA" || !m) return;
        linur.push({
          rod: rodun.indexOf(t.name),
          nafn: t.name,
          y: +y,
          heiti: m[3].replace("%{text}", gildiVid(t.text, i)),
          gildi: snida(+y, m[1]) + m[2],
          litur: litur(t, i)
        });
      });
      if (!linur.length) return;
      var naest = naestaRod(linur, mus.clientY);
      linur.sort(function (a, b) { return a.rod - b.rod; });

      var d = dags.split("-"), snid = gd._fullLayout.xaxis.hoverformat || "", daglegt = /%d/.test(snid);
      abending.textContent = "";
      var haus = document.createElement("p");
      haus.textContent = /%q/.test(snid) ? Math.ceil(+d[1] / 3) + ". ársfj. " + d[0]
        : (daglegt ? +d[2] + ". " : "") + MANUDIR[+d[1] - 1] + " " + d[0];
      abending.appendChild(haus);
      linur.forEach(function (l) {
        var lina = document.createElement("div");
        var lykill = document.createElement("i"), heiti = document.createElement("span"), gildi = document.createElement("b");
        lykill.style.background = l.litur;
        heiti.textContent = l.heiti;
        gildi.textContent = l.gildi;
        lina.append(lykill, heiti, gildi);
        abending.appendChild(lina);
      });
      var s = naest && skyringFyrir(naest.nafn, gd);
      if (s && s.timi && s.timi !== dags.slice(0, 7)) s = null;
      if (s) abending.appendChild(innihald(s, naest.litur));
      abending.classList.toggle("breid", !!s);
      abending.eigandi = gd;
      abending.hidden = false;
      stadsetja(mus.clientX, mus.clientY);
    }

    gd.on("plotly_hover", function (e) {
      var bent = new Date(e.xvals[0]).getTime(), best = Infinity;
      virk = null;
      e.points.forEach(function (p) {
        var d = String(p.x).slice(0, 10), fjarl = Math.abs(new Date(d).getTime() - bent);
        if (fjarl < best) { best = fjarl; virk = d; }
      });
      if (virk) teikna(virk, e.event);
    });
    // plotly lætur ekki vita þegar músin færist lóðrétt innan sama mánaðar
    gd.addEventListener("mousemove", function (e) { if (virk) teikna(virk, e); });
    gd.on("plotly_unhover", function () { virk = null; abending.hidden = true; });
  }

  // ── Niðurhal: gögn (CSV) og mynd (PNG) ────────────────────────────────────
  function skraarheiti(kort) {
    return kort.querySelector("h3").textContent.trim().toLowerCase()
      .replace(/ð/g, "d").replace(/þ/g, "th").replace(/æ/g, "ae").replace(/ö/g, "o")
      .normalize("NFD").replace(/[\u0300-\u036f]/g, "")
      .replace(/[^a-z0-9]+/g, "-").replace(/^-|-$/g, "");
  }
  function hladaNidur(slod, heiti) {
    var a = document.createElement("a");
    a.href = slod; a.download = heiti;
    document.body.appendChild(a); a.click(); a.remove();
  }

  function radirUrMynd(gd, forskeyti) {
    // Ein lína á hverja dagsetningu, einn dálkur á hverja röð
    var x = {}, nofn = [];
    gd.data.forEach(function (t) {
      if (!t.name || !t.x || erTengilina(t)) return;
      var as = gd._fullLayout["yaxis" + String(t.yaxis || "y").slice(1)] || {};
      var hlutfall = /%/.test(as.tickformat || "");
      var nafn = forskeyti + t.name + (hlutfall ? " (%)" : "");
      if (nofn.indexOf(nafn) < 0) nofn.push(nafn);
      var ys = [].concat(t.y);
      [].concat(t.x).forEach(function (d, i) {
        var y = ys[i];
        if (y === null || y === undefined || y === "NA") return;
        d = String(d).slice(0, 10);
        (x[d] = x[d] || {})[nafn] = String(+(hlutfall ? y * 100 : y).toFixed(4)).replace(".", ",");
      });
    });
    return { x: x, nofn: nofn };
  }

  function csv(kort) {
    var linur;
    var myndir = alla(".js-plotly-plot", kort);
    if (myndir.length) {
      var allt = {}, nofn = [];
      myndir.forEach(function (gd) {
        var titill = gd.closest("[data-heiti]");
        var r = radirUrMynd(gd, titill ? titill.dataset.heiti + ": " : "");
        nofn = nofn.concat(r.nofn);
        Object.keys(r.x).forEach(function (d) { allt[d] = Object.assign(allt[d] || {}, r.x[d]); });
      });
      linur = [["dagsetning"].concat(nofn)].concat(Object.keys(allt).sort().map(function (d) {
        return [d].concat(nofn.map(function (n) { return allt[d][n] || ""; }));
      }));
    } else {
      linur = [];
      alla("table", kort).filter(function (t) { return t.offsetParent !== null; }).forEach(function (t) {
        var titill = t.closest("[data-heiti]");
        if (titill) linur.push([titill.dataset.heiti]);
        alla("tr", t).forEach(function (tr) {
          linur.push(alla("th,td", tr).filter(function (c) { return !c.classList.contains("sula"); })
            .map(function (c) { return c.textContent.trim().replace(/\u2212/g, "-").replace(/^–$/, ""); }));
        });
      });
    }
    var texti = linur.map(function (l) {
      return l.map(function (c) { return /[;"\n]/.test(c) ? '"' + c.replace(/"/g, '""') + '"' : c; }).join(";");
    }).join("\r\n");
    var slod = URL.createObjectURL(new Blob(["\ufeff" + texti], { type: "text/csv;charset=utf-8" }));
    hladaNidur(slod, skraarheiti(kort) + ".csv");
    setTimeout(function () { URL.revokeObjectURL(slod); }, 1000);
  }

  function png(kort) {
    // Myndin er flutt út með titli, skýringum og heimild svo hún standi ein og sér
    // Í korti með valhnöppum er það myndin sem sést
    var gd = alla(".js-plotly-plot", kort).find(function (m) { return m.offsetParent !== null; });
    var syn = gd.closest("[data-heiti]");
    var heimild = kort.querySelector("figcaption"), undir = kort.querySelector(".undir");
    var titill = kort.querySelector("h3").textContent + (syn ? " – " + syn.dataset.heiti.toLowerCase() : "");
    var u = JSON.parse(JSON.stringify(gd.layout));
    var b = 1100, h = 620;
    delete u.width; delete u.height; u.autosize = false;
    u.paper_bgcolor = "#ffffff"; u.plot_bgcolor = "#ffffff";
    u.title = { text: "<b>" + titill + "</b>" + (undir ? "<br><span style='font-size:14px'>" + undir.textContent + "</span>" : ""),
                x: 0.02, xanchor: "left", y: 0.96, yanchor: "top", font: { size: 20, color: "#1b2733" } };
    u.showlegend = !!kort.querySelector(".skyring");
    u.legend = { orientation: "h", x: 0, y: -0.1, yanchor: "top" };
    u.margin = { l: 60, r: 30, t: 90, b: 110 };
    if (heimild) {
      u.annotations = (u.annotations || []).concat([{ text: heimild.textContent, xref: "paper", yref: "paper",
        x: 1, y: 0, xanchor: "right", yanchor: "top", yshift: -80, showarrow: false, font: { size: 12, color: "#5b6876" } }]);
    }
    var rodun = skyringarod(kort);
    var data = gd.data.map(function (t) {
      return Object.assign({}, t, { showlegend: !erTengilina(t), legendrank: 1000 + rodun.indexOf(t.name) });
    });
    Plotly.toImage({ data: data, layout: u, config: { locale: "is" } },
      { format: "png", width: b, height: h, scale: 2 }).then(function (slod) {
        hladaNidur(slod, skraarheiti(kort) + ".png");
      });
  }

  function takki_(texti, titill, fall) {
    var b = document.createElement("button");
    b.type = "button"; b.textContent = texti; b.title = titill;
    b.setAttribute("aria-label", titill);
    b.addEventListener("click", fall);
    return b;
  }
  function virkjaNidurhal(kort) {
    var stadur = kort.querySelector(".takkar");
    var myndir = alla(".plotly.html-widget", kort).length;
    if (!stadur || (!myndir && !kort.querySelector("table:not(.munur)"))) return;
    stadur.appendChild(takki_("CSV", "Sækja gögnin sem CSV", function () { csv(kort); }));
    var spjold = alla(".spjald", kort);
    var einMyndIEinu = myndir === 1 || (spjold.length > 0 && spjold.every(function (s) {
      return alla(".plotly.html-widget", s).length === 1;
    }));
    if (einMyndIEinu) stadur.appendChild(takki_("PNG", "Sækja myndina sem PNG", function () { png(kort); }));
  }

  // ── Ræsing ────────────────────────────────────────────────────────────────
  smidaValmynd();
  var upp = document.getElementById("uppfaert"), stadur = document.getElementById("uppfaert-stadur");
  if (upp && stadur) stadur.appendChild(upp);
  alla(".vixlkort").forEach(virkjaVixlkort);
  alla(".kort").forEach(function (k) { virkjaSkyringar(k); virkjaNidurhal(k); });
  virkjaBreytingahak();
  virkjaFlokkaskyringar();
  if (takki) takki.addEventListener("click", function () {
    var opin = document.body.classList.toggle("valmynd-opin");
    takki.setAttribute("aria-expanded", String(opin));
  });
  document.body.classList.add("tilbuid");
  synaSidu();
  window.addEventListener("hashchange", synaSidu);
  // Myndirnar eru teiknaðar eftir þetta; stillum stærðina þegar þær eru til
  window.addEventListener("load", function () {
    adlagaMyndir();
    alla(".js-plotly-plot").forEach(virkjaAbendingu);
  });
  window.addEventListener("beforeprint", function () { document.body.classList.add("prentun"); adlagaMyndir(); });
  window.addEventListener("afterprint", function () { document.body.classList.remove("prentun"); adlagaMyndir(); });
})();
