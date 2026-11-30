/* Site du projet ARDL : calculs du simulateur, tableaux et graphiques SVG.
   Toutes les valeurs viennent de window.DONNEES, écrit par R/06_site.R à partir
   des fichiers site_data/ produits par R/script_rapport.R. Aucun chiffre n'est
   tapé ici. Le simulateur applique les effets cumulés du modèle en différences. */
(function () {
  "use strict";
  const D = window.DONNEES;
  if (!D) { document.body.insertAdjacentHTML("afterbegin", "<p style='padding:20px'>Données absentes : lancer R/06_site.R.</p>"); return; }

  // ---------------------------------------------------------------- formats
  const NF = {};
  const nf = (d) => NF[d] || (NF[d] = new Intl.NumberFormat("fr-FR", { minimumFractionDigits: d, maximumFractionDigits: d }));
  const NB = " ", MOINS = "−";
  const zero = (x, d) => (Math.round(Math.abs(x) * Math.pow(10, d)) === 0 ? 0 : x);
  const fmt = (x, d = 1) => (x == null || isNaN(x)) ? "–" : nf(d).format(zero(x, d)).replace(/-/g, MOINS).replace(/ | /g, " ");
  const sgn = (x, d = 1) => (zero(x, d) > 0 ? "+" : "") + fmt(x, d);
  const pct = (x, d = 1) => (zero(x, d) === 0 ? "0" : sgn(x, d)) + NB + "%";
  const pctNu = (x, d = 1) => fmt(x, d) + NB + "%";            // sans signe + (intervalles)
  const dol = (x, d = 2) => fmt(x, d) + NB + "$";
  const pv = (p) => p < 0.001 ? "<" + NB + "0,001" : fmt(p, 3);
  const exact = (L) => (Math.exp(L) - 1) * 100;                 // log -> %
  const millier = (x) => Math.round(x / 1000) * 1000;
  const MOIS = ["janvier", "février", "mars", "avril", "mai", "juin", "juillet", "août", "septembre", "octobre", "novembre", "décembre"];
  const MC_ = ["janv.", "févr.", "mars", "avr.", "mai", "juin", "juil.", "août", "sept.", "oct.", "nov.", "déc."];
  const am = (s) => s.split("-").map(Number);
  const moisFr = (s) => { const [a, m] = am(s); return MOIS[m - 1] + " " + a; };
  const moisCourt = (s) => { const [a, m] = am(s); return MC_[m - 1] + " " + a; };
  const tAn = (s) => { const [a, m] = am(s); return a + (m - 1) / 12; };
  const decaler = (s, k) => { const [a, m] = am(s); const n = a * 12 + m - 1 + k; return Math.floor(n / 12) + "-" + String(n % 12 + 1).padStart(2, "0"); };
  const point = (x, d) => fmt(x, d) + NB + (Math.abs(x) < 2 ? "point" : "points");
  const $ = (id) => document.getElementById(id);
  const $$ = (s, r = document) => Array.from(r.querySelectorAll(s));
  const NS = "http://www.w3.org/2000/svg";
  const svgEl = (tag, a = {}) => { const e = document.createElementNS(NS, tag); for (const k in a) e.setAttribute(k, a[k]); return e; };

  // ---------------------------------------------------------------- données
  const C = D.coef, Dd = C.differences, M = D.mult, S = D.series, T = D.tests, X = D.comp, ST = D.stress, R22 = D.r22;
  const p0 = C.p0, H = M.length - 1, hs = M.map((r) => r.h);
  const COUL = { obs: "#000000", mod: "#0072B2", wti: "#E69F00", r10: "#56B4E9", nasdaq: "#009E73", gris: "#999999" };
  const FAC = [
    { k: "wti", nom: "Pétrole", s: (v) => Math.log(1 + v / 100) },
    { k: "r10", nom: "Taux", s: (v) => v },
    { k: "nasdaq", nom: "Nasdaq", s: (v) => Math.log(1 + v / 100) }];
  const m = (k, h, q = "") => M[h]["m_" + k + q];
  const sig = (k, h) => m(k, h, "_bas") > 0 || m(k, h, "_haut") < 0;
  const bande = (k, s, h) => { const a = m(k, h, "_bas") * s, b = m(k, h, "_haut") * s; return [Math.min(a, b), Math.max(a, b)]; };
  const horizonTxt = (h) => h === 0 ? "le mois du choc" : h + " mois";
  const covidMois = S.filter((r) => r.covid === 1).map((r) => r.date);
  const L = D.liens || {};

  // ---------------------------------------------------------------- valeurs du texte
  const parPeriode = (eff, avant) => X.effets_par_periode.filter((e) => e.effet === eff)[avant ? 0 : 1];
  const tav = parPeriode("taux_1", true), tap = parPeriode("taux_1", false);
  const Pr = X.prevision, prD = Pr.resume.find((r) => /différences/.test(r.methode)), prRW = Pr.resume.find((r) => /aléatoire/.test(r.methode));
  const dernier = S[S.length - 1];
  const ecarts = S.filter((r) => r.covid === 0 && r.ajuste_1mois_dollars != null).map((r) => Math.abs(r.clean / r.ajuste_1mois_dollars - 1) * 100).sort((a, b) => a - b);
  const mediane = (v) => v.length % 2 ? v[(v.length - 1) / 2] : (v[v.length / 2 - 1] + v[v.length / 2]) / 2;
  const perte1 = (pp, V) => millier(-V * exact(pp * m("r10", 1)) / 100);
  const obs22 = (R22.reel_dollars[11] / R22.depart_dollars - 1) * 100;
  const tr = ST.transmission;
  const V = {
    debut: moisFr(X.donnees.debut), fin: moisFr(X.donnees.fin), mois_fin: moisFr(C.date_fin), p0: fmt(p0, 2),
    ordre_d: Dd.ordre.join(", "), ordre_n: C.niveau.ordre.join(", "),
    F: fmt(T.bounds.F, 2), I0: fmt(T.bounds.I0_5, 2), t: fmt(T.bounds.t, 2),
    cle_nasdaq: pct(exact(m("nasdaq", 0) * Math.log(1.1))), cle_taux: pct(exact(m("r10", 1))), cle_petrole: pct(exact(m("wti", 12) * Math.log(1.1))),
    n_mois: X.donnees.n_mois, n_obs: Dd.n_obs, telecharge: (() => { const [a, mo, j] = X.donnees.telechargees_le.slice(0, 10).split("-").map(Number); return j + " " + MOIS[mo - 1] + " " + a; })(),
    n_covid: C.noms_covid.length, covid_debut: moisFr(covidMois[0]), covid_fin: moisFr(covidMois[covidMois.length - 1]),
    r2_pct: fmt(Dd.r2 * 100, 0), r2: fmt(Dd.r2, 2), sigma: fmt(Dd.sigma * 100, 1),
    reel_mois: moisFr(dernier.date), reel_obs: fmt(dernier.clean, 2), reel_mod: fmt(dernier.ajuste_1mois_dollars, 2), ecart_med: fmt(mediane(ecarts), 1),
    r10_log_h1: sgn(100 * m("r10", 1), 2), vif_max: fmt(Math.max(...Object.values(C.vif_differences)), 2),
    perte_1pt: fmt(perte1(1, 1e7), 0),
    fed_debut: moisFr(tr.debut), fed_fin: moisFr(tr.fin), fed_hausse: fmt(tr.hausse_fed_points, 2), dix_hausse: fmt(tr.hausse_10ans_points, 2), ratio: fmt(tr.ratio, 2),
    effet_fed: pct(exact(tr.ratio * m("r10", 1))),
    r22_depart: fmt(R22.depart_dollars, 2), r22_depart_d: dol(R22.depart_dollars), r22_mod: fmt(R22.modele_dollars[11], 2), r22_reel: fmt(R22.reel_dollars[11], 2),
    r22_var: sgn(obs22, 1), c_surprise: sgn(R22.contributions_points.surprise, 1), c_nasdaq: fmt(R22.contributions_points.dlnasdaq, 1),
    rupt_p: pv(X.rupture.p), rupt_date: moisFr(X.rupture.date), rupt_ic: moisFr(X.rupture.ic_bas) + " à " + moisFr(X.rupture.ic_haut), rupt_annee: X.rupture.date.slice(0, 4),
    rupt_bic_txt: X.rupture.ruptures_bic === 0 ? "n’en retient aucune" : "en retient " + X.rupture.ruptures_bic,
    taux_avant: pct(exact(tav.estimation / 100)), taux_apres: pct(exact(tap.estimation / 100)),
    taux_apres_ic: "[" + fmt(exact(tap.bas / 100)) + NB + "; " + fmt(exact(tap.haut / 100)) + "]",
    prev_debut: moisFr(Pr.debut_test), prev_fin: moisFr(Pr.fin_test), rmse: fmt(prD.RMSE_dollars, 2), rmse_rw: fmt(prRW.RMSE_dollars, 2),
    n_prev: Pr.n_previsions_1_mois, dm_debut: moisFr(decaler(Pr.fin_test, -(Pr.n_previsions_1_mois - 1))), dm_p: pv(Pr.dm_p),
    auteurs: L.auteurs || "", date_construction: (() => { const [a, mo, j] = D.genere_le.split("-").map(Number); return j + " " + MOIS[mo - 1] + " " + a; })(),
    mc_n: D.mc ? fmt(D.mc.N, 0) : "", mc_bloc: D.mc ? D.mc.bloc_mois : ""
  };
  // ICLN (site_data/composition_icln.json) et couverture (même calcul que le rapport, partie 7)
  const I = D.icln, dateFr = (s) => { const [a, mo, j] = s.split("-").map(Number); return j + (j === 1 ? "er" : "") + " " + MOIS[mo - 1] + " " + a; };
  if (I) Object.assign(V, {
    icln_lancement: dateFr(I.lancement), icln_indice: I.indice.replace(/ \(Net\)$/, ""), icln_n: String(I.nb_lignes),
    icln_actif: fmt(I.actif_net_dollars / 1e9, 2) + NB + "milliards de dollars", icln_rep_au: dateFr(I.repartition_au),
    icln_top15: pctNu(I.positions.reduce((a, p) => a + p.poids, 0)), icln_pays1: `${I.pays[0].pays} (${pctNu(I.pays[0].poids)})`,
    icln_histoire: I.historique_indice ? I.historique_indice.texte : "" });
  const stH1 = ST.paliers.find((r) => r.palier_points === 1 && r.h === 1).effet_pct, D1 = -stH1;
  const r10der = S[S.length - 1].r10, yv = r10der / 100, Dobl = (1 - Math.pow(1 + yv, -10)) / yv;
  Object.assign(V, { taux_h0: pct(exact(m("r10", 0))), taux_h3: pct(exact(m("r10", 3))), I1: fmt(T.bounds.I1_5, 2) });
  if (I) { const g = { producteurs: 0, equipement: 0, autre: 0 }; I.secteurs.forEach((s) => { g[s.groupe] += s.poids; });
    const [a, mo] = I.repartition_au.split("-").map(Number);
    Object.assign(V, { icln_prod: fmt(g.producteurs, 0), icln_equip: fmt(g.equipement, 0), icln_autre: fmt(g.autre, 0),
      icln_rep_au_court: (+I.repartition_au.slice(8)) + " " + MC_[mo - 1] + " " + a, icln_actif_court: fmt(I.actif_net_dollars / 1e9, 2) + NB + "Md$" }); }
  Object.assign(V, { d1: fmt(D1), r10_der: fmt(r10der, 2), d_obl: fmt(Dobl), couv: fmt(10 * D1 / Dobl) });
  $$("[data-v]").forEach((e) => { const k = e.dataset.v; if (!(k in V)) { console.warn("valeur absente :", k); return; } e.textContent = V[k]; });

  // Liens (lus dans liens.json ; un lien vide n'est pas affiché)
  $$("[data-lien]").forEach((a) => { const u = L[a.dataset.lien]; if (u) a.href = u; else (a.closest("li") || a).hidden = true; });
  const si = { montecarlo: !!D.mc, auteurs: !!L.auteurs, mcbornes: !!D.mcbornes };
  $$("[data-si]").forEach((e) => { e.hidden = !si[e.dataset.si]; });
  // Code R (extraits du script, voir R/06_site.R)
  $$("details.code").forEach((d) => { const c = D.code && D.code[d.dataset.code]; if (c) d.querySelector("code").textContent = c; else d.hidden = true; });

  // ---------------------------------------------------------------- composition d'ICLN
  if (I) {
    const esc = (t) => String(t).replace(/[&<>"']/g, (c) => ({ "&": "&amp;", "<": "&lt;", ">": "&gt;", '"': "&quot;", "'": "&#39;" }[c]));
    const grp = { producteurs: 0, equipement: 0, autre: 0 }; I.secteurs.forEach((s) => { grp[s.groupe] += s.poids; });
    const MET = { producteurs: ["Producteurs d’électricité", "#11734F"], equipement: ["Fabricants d’équipements", "#0072B2"], autre: ["Autres", "#AEB6BA"] };
    // 100 $ : un carré par dollar (arrondi au plus fort reste)
    const cles = ["producteurs", "equipement", "autre"], tot = cles.reduce((s, k) => s + grp[k], 0);
    const brut = cles.map((k) => grp[k] / tot * 100), ent = brut.map(Math.floor);
    let manque = 100 - ent.reduce((s, x) => s + x, 0);
    brut.map((v, i) => [v - ent[i], i]).sort((x, y) => y[0] - x[0]).forEach(([, i]) => { if (manque > 0) { ent[i]++; manque--; } });
    $("o-gaufre").innerHTML = cles.map((k, i) => `<i style="background:${MET[k][1]}"></i>`.repeat(ent[i])).join("");
    const groupeDe = (p) => /collectivit/i.test(p.secteur) ? "producteurs" : "equipement";
    const top10 = I.positions.slice(0, 10), mx10 = Math.max(...top10.map((p) => p.poids));
    $("o-top").innerHTML = top10.map((p) => `<div class="ligne-barre"><span class="lb-nom"><b>${esc(p.nom.replace(/ \(.*\)$/, ""))}</b><small>${esc(p.activite)} · ${esc(p.pays)}</small></span><span class="lb-axe"><i style="width:${p.poids / mx10 * 100}%;background:${MET[groupeDe(p)][1]}"></i></span><b class="lb-val">${fmt(p.poids, 1)}${NB}%</b></div>`).join("");
    const maxP = Math.max(...I.positions.map((p) => p.poids));
    $("t-positions").tBodies[0].innerHTML = I.positions.map((p) => `<tr><th scope="row"><i class="pastille" style="--c:${MET[groupeDe(p)][1]}"></i>${esc(p.nom)}<small class="activite-mob">${esc(p.activite)}</small></th><td class="col-activite">${esc(p.activite)}</td><td>${esc(p.pays)}</td><td class="nb"><span class="poids"><i style="width:${p.poids / maxP * 100}%"></i>${fmt(p.poids, 1)}${NB}%</span></td></tr>`).join("");
    const barres = (el, rows, cle, coul) => { const mx = Math.max(...rows.map((r) => r.poids));
      $(el).innerHTML = rows.map((r) => `<div class="ligne-barre ligne-simple"><span class="lb-nom">${esc(r[cle])}</span><span class="lb-axe"><i style="width:${r.poids / mx * 100}%;background:${coul}"></i></span><b class="lb-val">${fmt(r.poids, 1)}${NB}%</b></div>`).join(""); };
    barres("o-pays", I.pays.slice(0, 7), "pays", "#0E1A22"); barres("o-secteurs", I.secteurs, "libelle", "#4A5A66");
    $("o-source-icln").innerHTML = `Source : <a href="${esc(I.url_page)}" target="_blank" rel="noopener">iShares, page du fonds ICLN</a> (répartitions au ${dateFr(I.repartition_au)}) et <a href="${esc(I.url_positions)}" target="_blank" rel="noopener">fichier des positions</a> (au ${dateFr(I.positions_au)}) ; historique de l’indice : <a href="${esc(I.historique_indice.url)}" target="_blank" rel="noopener">S&amp;P Dow Jones Indices</a>. Relevé le ${dateFr(I.releve_le)}. Activités : description courte ajoutée par le groupe.`;
  } else { const s = $("icln"); if (s) s.hidden = true; }

  // barre de progression de la lecture
  const prog = $("progression");
  const majProg = () => { const h = document.documentElement.scrollHeight - innerHeight; prog.style.width = (h > 0 ? scrollY / h * 100 : 0) + "%"; };
  addEventListener("scroll", majProg, { passive: true }); majProg();

  // ---------------------------------------------------------------- infobulle
  const bulle = $("infobulle");
  const montrer = (ev, html) => { bulle.innerHTML = html; bulle.hidden = false; const w = bulle.offsetWidth, hgt = bulle.offsetHeight;
    let x = ev.clientX + 14, y = ev.clientY - hgt - 12; if (x + w > innerWidth - 8) x = ev.clientX - w - 14; if (y < 70) y = ev.clientY + 18;
    bulle.style.left = Math.max(8, x) + "px"; bulle.style.top = y + "px"; };
  const cacher = () => { bulle.hidden = true; };

  // ---------------------------------------------------------------- lexique au survol (mots soulignés en pointillés)
  const TERMES = {
    ardl: ["Modèle ARDL", "Modèle « autorégressif à retards échelonnés » : ICLN dépend de ses propres variations passées et des variations présentes et passées du pétrole, du taux et du Nasdaq."],
    bornes: ["Test aux bornes", "Test de Pesaran, Shin et Smith (2001) : existe-t-il un lien durable (de long terme) entre ICLN et les trois facteurs ? On compare une statistique F à deux seuils."],
    i0: ["Borne I(0)", "Seuil du test aux bornes : sous cette borne, on conclut qu’il n’y a pas de lien durable, quelle que soit la nature des séries."],
    r2: ["R²", "Part des variations mensuelles d’ICLN expliquée par le modèle : 0 = rien, 1 = tout."],
    cumul: ["Effet cumulé", "Variation totale d’ICLN, h mois après une hausse durable d’un facteur, les autres restant inchangés."],
    bootstrap: ["Bootstrap", "Méthode qui rejoue l’histoire des centaines de fois avec des erreurs tirées au hasard, pour obtenir un intervalle de confiance."],
    indicatrice: ["Indicatrice", "Variable qui vaut 1 un seul mois et 0 ailleurs : elle neutralise ce mois sans le retirer des données."],
    var: ["Valeur à risque", "Perte qui n’est dépassée que dans 5 % des simulations : une mesure classique du risque d’un portefeuille."],
    pointlog: ["Point de logarithme", "100 × variation du logarithme : proche d’une variation en % pour de petits chocs. Le site affiche les variations exactes en %."],
    mc: ["Monte-Carlo", "Des milliers de trajectoires simulées, pour voir la dispersion possible du cours et pas seulement l’effet moyen."] };
  $("o-lexique").innerHTML = Object.values(TERMES).map(([t, d]) => `<div><dt>${t}</dt><dd>${d}</dd></div>`).join("");
  let termeOuvert = null;
  const montrerTerme = (el, ev) => { const t = TERMES[el.dataset.terme]; if (!t) return; termeOuvert = el;
    const r = el.getBoundingClientRect(); montrer(ev && ev.clientX ? ev : { clientX: r.left + r.width / 2, clientY: r.top }, `<b>${t[0]}</b><br>${t[1]}`); };
  $$("dfn.terme").forEach((el) => { el.setAttribute("aria-describedby", "infobulle");
    el.addEventListener("pointerenter", (ev) => montrerTerme(el, ev)); el.addEventListener("pointerleave", () => cacher());
    el.addEventListener("focus", () => montrerTerme(el)); el.addEventListener("blur", () => cacher());
    el.addEventListener("click", (ev) => { ev.preventDefault(); if (termeOuvert === el && !bulle.hidden) cacher(); else montrerTerme(el, ev); }); });
  addEventListener("scroll", () => { if (termeOuvert) { cacher(); termeOuvert = null; } }, { passive: true });

  // ---------------------------------------------------------------- graphique SVG générique
  function graduations(min, max, n) {
    const brut = (max - min) / Math.max(1, n), e = Math.pow(10, Math.floor(Math.log10(brut)));
    const pas = [1, 2, 2.5, 5, 10].map((u) => u * e).find((p) => p >= brut * 0.85) || 10 * e;
    const out = []; for (let v = Math.ceil(min / pas - 1e-9) * pas; v <= max + 1e-9; v += pas) out.push(+v.toFixed(10));
    return { t: out, d: Math.max(0, -Math.floor(Math.log10(pas) + 1e-9)) + (pas / e === 2.5 ? 1 : 0) };
  }
  // o : x[], series[{y, coul, epais, tirets}], aires[{bas, haut, coul, op}], bandes[{x0, x1, coul, op}],
  //     hauteur, zero, yFmt, xTicks[{v, label}], info(i), marque (x), clic(i), titre (texte du panneau), yMin, yMax
  function graphe(cont, o) {
    cont._o = o;
    const W = Math.max(280, cont.clientWidth || 600), Hh = o.hauteur || 240;
    const mg = { g: o.mg || 52, d: 12, h: o.titre ? 24 : 10, b: o.sansAxeX ? 8 : 26 };
    const xs = o.x, x0 = o.xMin ?? xs[0], x1 = o.xMax ?? xs[xs.length - 1];
    let ys = []; (o.series || []).forEach((s) => s.y.forEach((v) => v != null && ys.push(v)));
    (o.aires || []).forEach((a) => { a.bas.forEach((v) => v != null && ys.push(v)); a.haut.forEach((v) => v != null && ys.push(v)); });
    if (o.zero) ys.push(0);
    let y0 = o.yMin ?? Math.min(...ys), y1 = o.yMax ?? Math.max(...ys); if (y1 - y0 < 1e-9) { y0 -= 1; y1 += 1; }
    const marge = (y1 - y0) * 0.06; if (o.yMin == null) y0 -= marge; if (o.yMax == null) y1 += marge;
    const gr = graduations(y0, y1, Hh < 170 ? 4 : 5);
    const X_ = (v) => mg.g + (v - x0) / (x1 - x0) * (W - mg.g - mg.d), Y_ = (v) => mg.h + (y1 - v) / (y1 - y0) * (Hh - mg.h - mg.b);
    const svg = svgEl("svg", { viewBox: `0 0 ${W} ${Hh}`, width: W, height: Hh, "aria-hidden": "true", focusable: "false" });
    if (o.titre) { const t = svgEl("text", { x: mg.g, y: 14, class: "titre-panneau" }); t.textContent = o.titre; svg.appendChild(t); }
    (o.bandes || []).forEach((b) => svg.appendChild(svgEl("rect", { x: X_(b.x0), y: mg.h, width: Math.max(1, X_(b.x1) - X_(b.x0)), height: Hh - mg.h - mg.b, fill: b.coul, "fill-opacity": b.op ?? 0.18 })));
    gr.t.forEach((v) => { const y = Y_(v); svg.appendChild(svgEl("line", { x1: mg.g, x2: W - mg.d, y1: y, y2: y, stroke: o.grille || "#E3E6E1" }));
      const t = svgEl("text", { x: mg.g - 7, y: y + 4, "text-anchor": "end" }); t.textContent = (o.yFmt || fmt)(v, gr.d); svg.appendChild(t); });
    if (o.zero && y0 < 0 && y1 > 0) svg.appendChild(svgEl("line", { x1: mg.g, x2: W - mg.d, y1: Y_(0), y2: Y_(0), stroke: "#5E676D", "stroke-width": 1 }));
    if (!o.sansAxeX) (o.xTicks || []).forEach((tk, i, a) => { const x = X_(tk.v); if (W < 480 && a.length > 6 && i % 2) return;
      svg.appendChild(svgEl("line", { x1: x, x2: x, y1: Hh - mg.b, y2: Hh - mg.b + 4, stroke: "#9AA3A8" }));
      const t = svgEl("text", { x, y: Hh - mg.b + 17, "text-anchor": "middle" }); t.textContent = tk.label; svg.appendChild(t); });
    const chemin = (y) => { let d = "", on = false; y.forEach((v, i) => { if (v == null) { on = false; return; } d += (on ? "L" : "M") + X_(xs[i]).toFixed(1) + "," + Y_(v).toFixed(1); on = true; }); return d; };
    (o.aires || []).forEach((a) => { let d = ""; a.haut.forEach((v, i) => { d += (i ? "L" : "M") + X_(xs[i]).toFixed(1) + "," + Y_(v).toFixed(1); });
      for (let i = a.bas.length - 1; i >= 0; i--) d += "L" + X_(xs[i]).toFixed(1) + "," + Y_(a.bas[i]).toFixed(1);
      svg.appendChild(svgEl("path", { d: d + "Z", fill: a.coul, "fill-opacity": a.op ?? 0.2, stroke: "none" })); });
    (o.series || []).forEach((s) => svg.appendChild(svgEl("path", { d: chemin(s.y), fill: "none", stroke: s.coul, "stroke-width": s.epais || 1.8, "stroke-dasharray": s.tirets || "none", "stroke-linejoin": "round", "stroke-linecap": "round" })));
    (o.series || []).filter((s) => s.points).forEach((s) => s.y.forEach((v, i) => v != null && svg.appendChild(svgEl("circle", { cx: X_(xs[i]), cy: Y_(v), r: 3, fill: s.coul }))));
    // étiquettes des bandes : rangées successives pour qu'aucune ne se chevauche
    const finRang = [];
    (o.etiquettes || []).forEach((e) => { const x = X_(e.x) + 3, w = e.texte.length * 6.2;
      let r = finRang.findIndex((f) => f < x); if (r < 0) { r = finRang.length; } finRang[r] = x + w + 6;
      const t = svgEl("text", { x, y: mg.h + 11 + r * 13, class: "etiquette-bande" }); t.textContent = e.texte; svg.appendChild(t); });
    if (o.marque != null) { const x = X_(o.marque); svg.appendChild(svgEl("line", { x1: x, x2: x, y1: mg.h, y2: Hh - mg.b, stroke: "#121C24", "stroke-dasharray": "3 3" }));
      (o.series || []).forEach((s) => { const i = xs.indexOf(o.marque); if (i >= 0 && s.y[i] != null) svg.appendChild(svgEl("circle", { cx: x, cy: Y_(s.y[i]), r: 5, fill: "#fff", stroke: s.coul, "stroke-width": 2.5 })); }); }
    const curseur = svgEl("line", { y1: mg.h, y2: Hh - mg.b, stroke: "#121C24", "stroke-opacity": 0.35, visibility: "hidden" }); svg.appendChild(curseur);
    const zone = svgEl("rect", { x: mg.g, y: 0, width: W - mg.g - mg.d, height: Hh, fill: "transparent", style: o.clic ? "cursor:pointer" : "" }); svg.appendChild(zone);
    const indice = (ev) => { const r = svg.getBoundingClientRect(), px = (ev.clientX - r.left) * W / r.width, v = x0 + (px - mg.g) / (W - mg.g - mg.d) * (x1 - x0);
      let b = 0; xs.forEach((xx, i) => { if (Math.abs(xx - v) < Math.abs(xs[b] - v)) b = i; }); return b; };
    if (o.info) { zone.addEventListener("pointermove", (ev) => { const i = indice(ev); curseur.setAttribute("x1", X_(xs[i])); curseur.setAttribute("x2", X_(xs[i])); curseur.setAttribute("visibility", "visible"); montrer(ev, o.info(i)); });
      zone.addEventListener("pointerleave", () => { curseur.setAttribute("visibility", "hidden"); cacher(); }); }
    if (o.clic) zone.addEventListener("click", (ev) => o.clic(indice(ev)));
    cont.replaceChildren(svg);
  }
  const aRedessiner = new Set();
  const dessiner = (cont, o) => { aRedessiner.add(cont); graphe(cont, o); };
  let attente = null;
  addEventListener("resize", () => { clearTimeout(attente); attente = setTimeout(() => aRedessiner.forEach((c) => c._o && graphe(c, c._o)), 120); });

  // Ticks d'années pour les séries mensuelles
  const xAn = S.map((r) => tAn(r.date));
  const ticksAns = (a0, a1, pas) => { const t = []; for (let a = Math.ceil(a0 / pas) * pas; a <= a1; a += pas) t.push({ v: a, label: String(a) }); return t; };
  const bandesChocs = (D.chocs || []).map((c) => ({ x0: tAn(c.debut), x1: tAn(c.fin) + 1 / 12, coul: /pétrol/i.test(c.type) ? COUL.wti : COUL.r10, op: 0.2 }));
  const bandeCovid = covidMois.length ? [{ x0: tAn(covidMois[0]), x1: tAn(covidMois[covidMois.length - 1]) + 1 / 12, coul: COUL.gris, op: 0.28 }] : [];

  // ---------------------------------------------------------------- accueil : cours d'ICLN et chocs étudiés
  (function () {
    const cont = $("g-accueil"); if (!cont) return;
    const nomChoc = (c) => (/pétrol/i.test(c.type) ? "Pétrole " : "Taux ") + (c.debut.slice(0, 4) === c.fin.slice(0, 4) ? c.debut.slice(0, 4) : c.debut.slice(0, 4) + "-" + c.fin.slice(2, 4));
    const et = (D.chocs || []).map((c) => ({ x: tAn(c.debut), texte: nomChoc(c) }));
    if (covidMois.length) et.push({ x: tAn(covidMois[0]), texte: "Covid" });
    et.sort((p, q) => p.x - q.x);
    dessiner(cont, { x: xAn, hauteur: 270, mg: 40, grille: "#24343F", yMax: Math.max(...S.map((r) => r.clean)) * 1.32, series: [{ y: S.map((r) => r.clean), coul: "#FFFFFF", epais: 2.2 }],
      bandes: bandesChocs.concat(bandeCovid).map((b) => Object.assign({}, b, { op: 0.26 })), etiquettes: et, xTicks: ticksAns(2008, 2026, 4), yFmt: (v, d) => fmt(v, d),
      info: (i) => `<b>${moisFr(S[i].date)}</b><br>ICLN : ${dol(S[i].clean)}${S[i].covid ? "<br><i>Covid : neutralisé</i>" : ""}` });
  })();

  // ---------------------------------------------------------------- G1 : les séries
  function g1() {
    const avecN = $("g1-nasdaq").checked, cont = $("g1");
    const panneaux = [
      { k: "clean", titre: "ICLN ($ par part)", coul: COUL.obs, f: (v, d) => fmt(v, d), u: "$" },
      { k: "wti", titre: "Pétrole WTI ($ par baril)", coul: COUL.wti, f: (v, d) => fmt(v, d), u: "$" },
      { k: "r10", titre: "Taux à 10 ans (%)", coul: COUL.r10, f: (v, d) => fmt(v, d), u: "%" }];
    if (avecN) panneaux.push({ k: "nasdaq", titre: "Nasdaq (points)", coul: COUL.nasdaq, f: (v, d) => fmt(v, 0), u: "points" });
    cont.replaceChildren();
    const info = (i) => `<b>${moisFr(S[i].date)}</b><br>ICLN : ${dol(S[i].clean)}<br>Pétrole : ${dol(S[i].wti)}<br>Taux : ${fmt(S[i].r10, 2)}${NB}%${avecN ? "<br>Nasdaq : " + fmt(S[i].nasdaq, 0) : ""}${S[i].covid ? "<br><i>Covid : neutralisé</i>" : ""}`;
    panneaux.forEach((p, j) => { const d = document.createElement("div"); cont.appendChild(d);
      dessiner(d, { x: xAn, hauteur: j === panneaux.length - 1 ? 150 : 124, titre: p.titre, sansAxeX: j !== panneaux.length - 1,
        series: [{ y: S.map((r) => r[p.k]), coul: p.coul, epais: 1.6 }], bandes: bandesChocs.concat(bandeCovid),
        xTicks: ticksAns(2008, 2026, 2), yFmt: p.f, info }); });
  }
  $("g1-nasdaq").addEventListener("change", g1); g1();

  // ---------------------------------------------------------------- G2 : réalité contre modèle
  const optG2 = { x: xAn, hauteur: 280, series: [{ y: S.map((r) => r.clean), coul: COUL.obs, epais: 1.6 }, { y: S.map((r) => r.ajuste_1mois_dollars), coul: COUL.mod, epais: 1.4 }],
    bandes: bandeCovid, xTicks: ticksAns(2008, 2026, 2), yFmt: (v, d) => fmt(v, d) + NB + "$",
    info: (i) => `<b>${moisFr(S[i].date)}</b><br>Observé : ${dol(S[i].clean)}<br>Modèle : ${S[i].ajuste_1mois_dollars == null ? "–" : dol(S[i].ajuste_1mois_dollars)}${S[i].covid ? "<br><i>Covid : neutralisé</i>" : ""}` };
  $("det-g2").addEventListener("toggle", () => { if ($("det-g2").open) dessiner($("g2"), optG2); });

  // ---------------------------------------------------------------- G3 : une carte par facteur (courbe + 4 horizons)
  const CHOCS_STD = [{ k: "wti", lib: "Pétrole +10 %", s: Math.log(1.1), coul: COUL.wti, phrase: "Faible, mais il dure" },
    { k: "r10", lib: "Taux à 10 ans +1 point", s: 1, coul: COUL.r10, phrase: "Fort, mais bref" },
    { k: "nasdaq", lib: "Nasdaq +10 %", s: Math.log(1.1), coul: COUL.nasdaq, phrase: "Le plus fort, et il ne s’efface pas" }];
  CHOCS_STD.forEach((c) => {
    const d = document.createElement("div"); d.className = "carte carte-pad effet-carte";
    const cases = [[0, "Mois du choc"], [1, "1 mois"], [3, "3 mois"], [12, "12 mois"]].map(([h, lab]) => { const [a, b] = bande(c.k, c.s, h), si = sig(c.k, h);
      return `<div class="effet-case${si ? "" : " ns"}"><span>${lab}</span><b>${pct(exact(m(c.k, h) * c.s))}</b><small>[${fmt(exact(a))}${NB}; ${fmt(exact(b))}]</small><em>${si ? "significatif" : "non significatif"}</em></div>`; }).join("");
    d.innerHTML = `<h3 class="effet-titre"><i style="--c:${c.coul}"></i>${c.lib.replace(" %", NB + "%")}</h3><p class="note-petite">${c.phrase}</p><div class="zone-graphique"></div><div class="effet-cases">${cases}</div>`;
    $("g3").appendChild(d);
    const y = hs.map((h) => exact(m(c.k, h) * c.s)), bas = hs.map((h) => exact(bande(c.k, c.s, h)[0])), haut = hs.map((h) => exact(bande(c.k, c.s, h)[1]));
    dessiner(d.querySelector(".zone-graphique"), { x: hs, hauteur: 190, zero: true, mg: 44, series: [{ y, coul: c.coul, epais: 2.4 }], aires: [{ bas, haut, coul: c.coul, op: 0.22 }],
      xTicks: [0, 6, 12, 18, 24].map((v) => ({ v, label: v + " m" })), yFmt: (v, dd) => fmt(v, dd) + NB + "%",
      info: (i) => `<b>${horizonTxt(hs[i])}</b><br>${pct(y[i])}<br>[${fmt(bas[i])}${NB}; ${fmt(haut[i])}]${sig(c.k, hs[i]) ? "" : "<br>non significatif"}` }); });

  // Coefficients
  const LIB = { "(Intercept)": ["Constante", "Tendance moyenne mensuelle"], dlwti: ["Pétrole", "variation du mois"], dr10: ["Taux à 10 ans", "variation du mois"], dlnasdaq: ["Nasdaq", "variation du mois"], dlclean: ["ICLN", ""] };
  $("t-coefs").tBodies[0].innerHTML = Object.entries(Dd.coefficients).filter(([k]) => !/^c20\d\dm/.test(k)).map(([k, v]) => {
    const r = k.match(/^L\((\w+),\s*(\d+)\)$/), base = r ? r[1] : k, lag = r ? +r[2] : 0, lib = LIB[base] || [base, ""];
    const quoi = base === "(Intercept)" ? lib[1] : base === "dlclean" ? `sa propre variation, il y a ${lag} mois` : lag ? `variation il y a ${lag} mois` : lib[1];
    return `<tr><th scope="row"><code>${k}</code></th><td>${lib[0]} : ${quoi}</td><td class="nb">${fmt(v, 3)}</td></tr>`; }).join("");

  // ---------------------------------------------------------------- tests
  const B = T.bounds, Pd = T.modele_differences.p_values;
  const QUOI = { "Breusch-Godfrey (12)": "Pas de répétition des erreurs d’un mois à l’autre (12 retards)", "Jarque-Bera": "Erreurs de forme normale", "Shapiro-Wilk": "Erreurs de forme normale (autre test)",
    "Breusch-Pagan": "Même dispersion des erreurs dans le temps", "ARCH-LM (12)": "Pas de périodes plus agitées que d’autres", "RESET (2 et 3)": "Pas de forme oubliée (relation bien linéaire)" };
  const lignes = [
    [`Test aux bornes (F), cas 3`, "Existence d’une relation de long terme", `F = ${fmt(B.F, 2)} ; I(0) = ${fmt(B.I0_5, 2)}`, '<span class="verdict neutre">pas de relation</span>'],
    [`Test aux bornes (t)`, "Même question, par le terme de rappel", `t = ${fmt(B.t, 2)} ; I(0) = ${fmt(B.t_I0_5, 2)}`, '<span class="verdict neutre">pas de relation</span>'],
    [`Test aux bornes (F), cas 2`, "Même question, constante dans la relation", `F = ${fmt(B.F_cas2, 2)} ; bornes ${fmt(B.I0_5_cas2, 2)} et ${fmt(B.I1_5_cas2, 2)}`, `<span class="verdict neutre">${B.conclusion_cas2}</span>`]]
    .concat(Object.entries(Pd).map(([k, p]) => [k, QUOI[k] || "", `p = ${pv(p)}`, p > 0.05 ? '<span class="verdict">validé</span>' : '<span class="verdict non">à surveiller</span>']))
    .concat([["CUSUM", "Coefficients stables dans le temps", "dans les bornes", T.modele_differences.cusum === "OK" ? '<span class="verdict">validé</span>' : '<span class="verdict non">hors bornes</span>'],
      ["CUSUM des carrés", "Variance stable dans le temps", "dans les bornes", T.modele_differences.cusumsq === "OK" ? '<span class="verdict">validé</span>' : '<span class="verdict non">hors bornes</span>']]);
  const QUESTIONS = { "Breusch-Godfrey (12)": "Les erreurs se répètent-elles d’un mois à l’autre\u00a0?", "Jarque-Bera": "Ont-elles une forme normale\u00a0?", "Shapiro-Wilk": "Une forme normale (second test)\u00a0?",
    "Breusch-Pagan": "Leur dispersion change-t-elle dans le temps\u00a0?", "ARCH-LM (12)": "Y a-t-il des périodes plus agitées\u00a0?", "RESET (2 et 3)": "La forme du modèle est-elle la bonne\u00a0?" };
  const checks = Object.entries(Pd).map(([k, p]) => [QUESTIONS[k] || k, k, "p = " + pv(p), p > 0.05])
    .concat([["Les coefficients restent-ils stables\u00a0?", "CUSUM et CUSUM²", "dans les bornes", T.modele_differences.cusum === "OK" && T.modele_differences.cusumsq === "OK"]]);
  const nOk = checks.filter((c) => c[3]).length;
  $("o-titre-checks").textContent = `${checks.length} contrôles, ${nOk === checks.length ? "tous validés" : nOk + " validés"}`;
  $("o-checks").innerHTML = checks.map(([q, t, r, ok]) => `<div class="check"><span class="check-icone${ok ? "" : " non"}" aria-label="${ok ? "validé" : "à surveiller"}">${ok ? "✓" : "!"}</span><span class="check-q">${q}</span><span class="check-t">${t}</span><b class="check-r">${r}</b></div>`).join("");
  (function frise() {
    const t = (s) => tAn(s), a0 = t(X.donnees.debut), a1 = t(X.donnees.fin), W = 560, pos = (s) => (t(s) - a0) / (a1 - a0) * W;
    const sv = svgEl("svg", { viewBox: `0 0 ${W + 20} 84`, width: "100%", "aria-hidden": "true" });
    sv.appendChild(svgEl("rect", { x: pos(X.rupture.ic_bas), y: 22, width: pos(X.rupture.ic_haut) - pos(X.rupture.ic_bas), height: 28, rx: 4, fill: "#56B4E9", "fill-opacity": 0.28 }));
    sv.appendChild(svgEl("line", { x1: 0, x2: W, y1: 36, y2: 36, stroke: "#AEB6BA", "stroke-width": 2 }));
    sv.appendChild(svgEl("line", { x1: pos(X.rupture.date), x2: pos(X.rupture.date), y1: 14, y2: 58, stroke: "#0E1A22", "stroke-width": 3 }));
    const lab = svgEl("text", { x: pos(X.rupture.date), y: 10, "text-anchor": "middle", class: "frise-txt-fort" }); lab.textContent = moisFr(X.rupture.date); sv.appendChild(lab);
    for (let y = Math.ceil(a0 / 3) * 3; y <= a1; y += 3) { const tx = svgEl("text", { x: (y - a0) / (a1 - a0) * W, y: 76, "text-anchor": "middle", class: "frise-txt" }); tx.textContent = y; sv.appendChild(tx); }
    $("o-frise").replaceChildren(sv);
  })();
  $("o-bar-mod").style.width = (prD.RMSE_dollars / prRW.RMSE_dollars * 100) + "%";
  (function jauge() {
    const max = Math.max(6, Math.ceil(T.bounds.I1_5 + 1.5)), p = (v) => (v / max * 100) + "%", J = $("o-jauge");
    J.querySelector(".j1").style.width = p(T.bounds.I0_5); J.querySelector(".j2").style.width = `calc(${p(T.bounds.I1_5)} - ${p(T.bounds.I0_5)})`;
    J.querySelector(".jauge-marque").style.left = p(T.bounds.F);
    J.querySelector(".aI0").style.left = p(T.bounds.I0_5); J.querySelector(".aI1").style.left = p(T.bounds.I1_5); J.querySelector(".amax").textContent = max;
  })();
  $("t-tests").tBodies[0].innerHTML = lignes.map((l) => `<tr><th scope="row">${l[0]}</th><td>${l[1]}</td><td>${l[2]}</td><td>${l[3]}</td></tr>`).join("");
  $("l-tests").innerHTML = [
    `Bornes au seuil de 5 % (cas 3) : I(0) = ${fmt(B.I0_5, 3)} et I(1) = ${fmt(B.I1_5, 3)} pour F = ${fmt(B.F, 3)} ; pour le test t, I(0) = ${fmt(B.t_I0_5, 3)} et I(1) = ${fmt(B.t_I1_5, 3)} pour t = ${fmt(B.t, 3)}.`,
    `Cas 2 (constante dans la relation de long terme) : F = ${fmt(B.F_cas2, 3)}, entre I(0) = ${fmt(B.I0_5_cas2, 3)} et I(1) = ${fmt(B.I1_5_cas2, 3)} : ${B.conclusion_cas2}. Le cas 3 est retenu (rapport, partie 5).`,
    `Modèle en niveau, ARDL(${C.niveau.ordre.join(", ")}) : ` + Object.entries(T.modele_niveau.p_values).map(([k, p]) => `${k} p = ${pv(p)}`).join(" ; ") + ".",
    T.normalite + "."].map((x) => `<li>${x}</li>`).join("");
  $("t-station").tBodies[0].innerHTML = T.stationnarite.map((r) => `<tr><th scope="row">${{ lclean: "ICLN (log)", lwti: "Pétrole (log)", r10: "Taux à 10 ans", lnasdaq: "Nasdaq (log)" }[r.variable] || r.variable}</th>` +
    ["adf_p_niveau", "pp_p_niveau", "kpss_p_niveau", "adf_p_diff", "pp_p_diff", "kpss_p_diff"].map((k) => `<td class="nb">${fmt(r[k], 3)}</td>`).join("") + `<td>${r.ordre}</td></tr>`).join("");
  if (D.mcbornes) $("p-mcbornes").textContent = D.mcbornes;

  // ---------------------------------------------------------------- simulateur
  const R_ = { p: $("r-petrole"), t: $("r-taux"), n: $("r-nasdaq"), h: $("r-horizon") };
  const N_ = { p: $("n-petrole"), t: $("n-taux"), n: $("n-nasdaq"), h: $("n-horizon") };
  const lireMontant = (inp) => { const v = +String(inp.value).replace(/[^\d]/g, ""); return v > 0 ? v : 0; };
  const ecrireMontant = (inp) => { const v = lireMontant(inp); inp.value = fmt(v, 0); };
  const lire = () => ({ p: +R_.p.value, t: +R_.t.value, n: +R_.n.value, h: +R_.h.value });
  const chocsDe = (v) => ({ wti: FAC[0].s(v.p), r10: FAC[1].s(v.t), nasdaq: FAC[2].s(v.n) });
  const Lh = (s, h) => FAC.reduce((a, f) => a + m(f.k, h) * s[f.k], 0);
  let interagi = false, minuteur = null;
  const fmtTaux = (t) => sgn(t, Number.isInteger(t) ? 0 : (Number.isInteger(t * 2) ? 1 : 2));
  const libChoc = (v) => { const p = []; if (v.p) p.push(`pétrole ${pct(v.p, 0)}`); if (v.t) p.push(`taux ${fmtTaux(v.t)}${NB}${Math.abs(v.t) < 2 ? "point" : "points"}`); if (v.n) p.push(`Nasdaq ${pct(v.n, 0)}`); return p.length ? p.join(", ") : "aucun (risque de base seul)"; };

  function maj() {
    const v = lire(), s = chocsDe(v), h = v.h, Vm = lireMontant($("i-montant"));
    $("v-petrole").textContent = pct(v.p, 0); $("v-taux").textContent = fmtTaux(v.t) + NB + (Math.abs(v.t) < 2 ? "point" : "points");
    $("v-nasdaq").textContent = pct(v.n, 0); $("v-horizon").textContent = horizonTxt(h);
    R_.p.setAttribute("aria-valuetext", `pétrole ${pct(v.p, 0)}`); R_.t.setAttribute("aria-valuetext", `taux ${fmtTaux(v.t)} ${Math.abs(v.t) < 2 ? "point" : "points"}`);
    R_.n.setAttribute("aria-valuetext", `Nasdaq ${pct(v.n, 0)}`); R_.h.setAttribute("aria-valuetext", horizonTxt(h));
    Object.keys(R_).forEach((k) => { if (document.activeElement !== N_[k]) N_[k].value = R_[k].value; });
    const actifs = FAC.filter((f) => s[f.k] !== 0), Lv = Lh(s, h), eff = exact(Lv);
    $("o-libelle").textContent = "Effet sur ICLN " + (h === 0 ? "le mois du choc" : "après " + h + " mois");
    $("o-total").textContent = pct(eff); $("o-prix").textContent = dol(p0 * Math.exp(Lv));
    $("o-log").textContent = sgn(100 * Lv, 2).replace(/^\+?0,00$/, "0,00");
    const gain = millier(Vm * (Math.exp(Lv) - 1));
    $("o-gain-lib").textContent = `Sur ${dol(Vm, 0)} investis`; $("o-gain").textContent = `${gain === 0 ? "0" : sgn(gain, 0)}${NB}$`;
    const unSeul = actifs.length === 1; $("o-ic-phrase").hidden = !unSeul;
    if (unSeul) { const f = actifs[0], [a, b] = bande(f.k, s[f.k], h); $("o-ic").textContent = pctNu(exact(a)) + " à " + pctNu(exact(b)); $("o-icp").textContent = fmt(p0 * Math.exp(a), 2) + " à " + dol(p0 * Math.exp(b)); }
    else { $("o-ic").textContent = ""; $("o-icp").textContent = ""; }
    // contributions
    let maxi = 1; FAC.forEach((f) => { const [a, b] = bande(f.k, s[f.k], h); maxi = Math.max(maxi, Math.abs(exact(a)), Math.abs(exact(b)), Math.abs(exact(m(f.k, h) * s[f.k]))); });
    const pos = (x) => 50 + 50 * x / (maxi * 1.08);
    $("o-contrib").innerHTML = FAC.map((f) => { const c = exact(m(f.k, h) * s[f.k]), [a, b] = bande(f.k, s[f.k], h), si = sig(f.k, h);
      if (s[f.k] === 0) return `<div class="contrib"><span class="contrib-nom">${f.nom}</span><div class="contrib-axe"></div><span class="contrib-val contrib-aucun">aucun choc</span></div>`;
      const g = Math.min(pos(0), pos(c)), w = Math.abs(pos(c) - pos(0));
      return `<div class="contrib"><span class="contrib-nom">${f.nom}</span><div class="contrib-axe"><i class="contrib-barre${si ? "" : " ns"}" style="left:${g}%;width:${w}%;--c:${COUL[f.k]}"></i><i class="contrib-moustache" style="left:${pos(exact(a))}%;width:${Math.max(0.6, pos(exact(b)) - pos(exact(a)))}%"></i></div><span class="contrib-val">${pct(c)}<small class="${si ? "" : "ns"}">${si ? "significatif" : "non significatif"}</small></span></div>`; }).join("");
    // messages
    const msg = [];
    if (actifs.length > 1) msg.push(["", "Plusieurs facteurs bougent : l’intervalle à 95 % est donné pour chacun (moustaches), pas pour la somme, car les intervalles ne s’additionnent pas."]);
    const nsActifs = actifs.filter((f) => !sig(f.k, h));
    if (nsActifs.length) msg.push(["alerte", `À cet horizon, l’effet ${nsActifs.map((f) => ({ wti: "du pétrole", r10: "du taux", nasdaq: "du Nasdaq" }[f.k])).join(" et ")} n’est pas significatif : son intervalle à 95 % contient zéro. On ne peut pas dire qu’il diffère de zéro, ce qui ne veut pas dire qu’il est nul.` +
      (nsActifs.some((f) => f.k === "r10") ? ` Depuis ${moisFr(X.rupture.date)}, l’effet du taux à un mois est plus fort : ${V.taux_apres} (section Fiabilité).` : "")]);
    if (!actifs.length) msg.push(["", "Aucun choc : le cours reste à son dernier niveau. Réglez un curseur ou choisissez un choc type."]);
    $("o-messages").innerHTML = msg.map(([c, t]) => `<p class="${c}">${t}</p>`).join("");
    // trajectoire G4
    const y = hs.map((hh) => exact(Lh(s, hh))); let aires = [];
    if (unSeul) { const f = actifs[0]; aires = [{ bas: hs.map((hh) => exact(bande(f.k, s[f.k], hh)[0])), haut: hs.map((hh) => exact(bande(f.k, s[f.k], hh)[1])), coul: COUL[f.k], op: 0.22 }]; }
    $("g4-bande").textContent = unSeul ? "La zone colorée est l’intervalle à 95 % de l’effet, mois par mois." : "";
    dessiner($("g4"), { x: hs, hauteur: 230, zero: true, marque: h, series: [{ y, coul: unSeul ? COUL[actifs[0].k] : COUL.mod, epais: 2.4 }], aires,
      xTicks: [0, 3, 6, 9, 12, 15, 18, 21, 24].map((x) => ({ v: x, label: x === 0 ? "0" : x + " m" })), yFmt: (x, d) => fmt(x, d) + NB + "%",
      info: (i) => `<b>${horizonTxt(hs[i])}</b><br>${pct(y[i])} · ${dol(p0 * Math.exp(Lh(s, hs[i])))}${aires.length ? `<br>[${fmt(aires[0].bas[i])}${NB}; ${fmt(aires[0].haut[i])}]` : ""}`,
      clic: (i) => { R_.h.value = hs[i]; interagi = true; maj(); } });
    // bandeau mobile, annonce, chocs types, URL
    $("b-effet").textContent = pct(eff); $("b-horizon").textContent = horizonTxt(h); $("b-prix").textContent = dol(p0 * Math.exp(Lv));
    clearTimeout(minuteur); minuteur = setTimeout(() => { $("o-annonce").textContent = `Effet sur ICLN ${h === 0 ? "le mois du choc" : "après " + h + " mois"} : ${pct(eff)}, soit ${dol(p0 * Math.exp(Lv))} par part.`; }, 300);
    $$(".choc-type").forEach((b) => { const r = b.dataset.reglage.split(",").map(Number); b.setAttribute("aria-pressed", String(!b.classList.contains("choc-zero") && r[0] === v.p && r[1] === v.t && r[2] === v.n && r[3] === h)); });
    if (interagi) try { history.replaceState(null, "", `#simulateur?p=${v.p}&t=${v.t}&n=${v.n}&h=${h}`); } catch (e) { /* page intégrée : adresse non modifiable */ }
    majMC(v, s);
  }
  const regler = (r) => { R_.p.value = r[0]; R_.t.value = r[1]; R_.n.value = r[2]; R_.h.value = r[3]; maj(); };
  Object.keys(R_).forEach((k) => {
    R_[k].addEventListener("input", () => { interagi = true; maj(); });
    N_[k].addEventListener("change", () => { const mi = +R_[k].min, ma = +R_[k].max, st = +R_[k].step; let x = +N_[k].value; if (isNaN(x)) x = 0;
      x = Math.min(ma, Math.max(mi, Math.round(x / st) * st)); N_[k].value = x; R_[k].value = x; interagi = true; maj(); }); });
  $$(".choc-type").forEach((b) => b.addEventListener("click", () => { interagi = true; regler(b.dataset.reglage.split(",").map(Number)); }));
  $("i-montant").addEventListener("change", () => { ecrireMontant($("i-montant")); maj(); });
  $("i-montant").addEventListener("input", () => maj());
  const lireURL = () => { const h = location.hash, q = h.indexOf("?"); if (!/^#simulateur/.test(h) || q < 0) return false;
    const p = new URLSearchParams(h.slice(q + 1)), r = ["p", "t", "n", "h"].map((k) => p.has(k) ? +p.get(k) : null);
    if (r.some((x) => x == null || isNaN(x))) return false; regler(r); setTimeout(() => $("simulateur").scrollIntoView(), 0); return true; };
  addEventListener("hashchange", lireURL);

  // ---------------------------------------------------------------- stress test
  function stress() {
    const Vm = lireMontant($("i-montant-stress")), paliers = [...new Set(ST.paliers.map((r) => r.palier_points))], hst = [...new Set(ST.paliers.map((r) => r.h))];
    const cel = (pp, hh) => ST.paliers.find((r) => r.palier_points === pp && r.h === hh);
    $("th-perte").textContent = `Perte sur ${Vm >= 1e6 && Vm % 1e6 === 0 ? fmt(Vm / 1e6, 0) + NB + "M$" : dol(Vm, 0)} à 1 mois`;
    $("t-stress-tab").tBodies[0].innerHTML = paliers.map((pp) => `<tr><th scope="row">+${fmt(pp, pp % 1 ? 1 : 0)}${NB}${pp < 2 ? "point" : "points"}</th>` +
      hst.map((hh) => `<td class="${sig("r10", hh) ? "" : "ns"}${hh === 1 ? " col-forte" : ""}">${pct(cel(pp, hh).effet_pct)}</td>`).join("") +
      `<td class="perte"><span class="perte-barre" style="width:${Vm > 0 ? perte1(pp, Vm) / perte1(Math.max(...paliers), Vm) * 120 : 0}px"></span>${fmt(perte1(pp, Vm), 0)}${NB}$</td></tr>`).join("");
  }
  $("i-montant-stress").addEventListener("change", () => { ecrireMontant($("i-montant-stress")); stress(); });
  $("i-montant-stress").addEventListener("input", stress);
  stress();

  // ---------------------------------------------------------------- Monte-Carlo
  let modeMC = "historique";
  function majMC(v, s) {
    if (!D.mc) return;
    const Q = D.mc[modeMC], probs = D.mc.probs, h = v.h, Vm = lireMontant($("i-montant"));
    const Ls = hs.map((hh) => Lh(s, hh)), qi = (p) => Math.round(p * 100);
    const prix = (p, hh) => p0 * Math.exp(Q[qi(p)][hh] + Ls[hh]);
    $("mc-choc").textContent = libChoc(v); $("mc-h").textContent = horizonTxt(h);
    $("mc-mediane").textContent = dol(prix(0.5, h));
    $("mc-90").textContent = fmt(prix(0.05, h), 2) + " et " + dol(prix(0.95, h));
    // probabilité de finir sous p0 : quantile où Q + L franchit 0
    const col = Q.map((q) => q[h] + Ls[h]); let pr = 0;
    if (col[0] >= 0) pr = 0; else if (col[100] < 0) pr = 100; else { for (let i = 0; i < 100; i++) if (col[i] < 0 && col[i + 1] >= 0) { pr = (probs[i] + (probs[i + 1] - probs[i]) * (-col[i]) / (col[i + 1] - col[i])) * 100; break; } }
    $("mc-proba").textContent = pctNu(pr, 0);
    $("mc-montant").textContent = dol(Vm, 0);
    const perte = millier(-Vm * (Math.exp(col[5]) - 1));
    $("mc-var").textContent = perte > 0 ? fmt(perte, 0) + NB + "$" : "aucune perte";
    // éventail G7
    const passe = S.slice(-24), xp = passe.map((r) => tAn(r.date)), t0 = tAn(C.date_fin), xf = hs.map((hh) => t0 + (hh + 1) / 12);
    const x = xp.concat(xf), n0 = xp.length, nul = new Array(n0 - 1).fill(null);
    const fut = (p) => nul.concat([p0], hs.map((hh) => prix(p, hh)));
    const ext = (p) => [p0].concat(hs.map((hh) => prix(p, hh)));
    const xa = [t0].concat(xf);
    const cont = $("g7");
    const lab = (t) => { const a = Math.floor(t + 1e-6), mo = Math.round((t - a) * 12); return MC_[mo] + " " + a; };
    const tk = []; for (let i = 0; i < x.length; i += 6) tk.push({ v: x[i], label: lab(x[i]) });
    const o = { x, hauteur: 300, xMin: x[0], xMax: x[x.length - 1], marque: xf[h],
      series: [{ y: passe.map((r) => r.clean).concat(new Array(xf.length).fill(null)), coul: COUL.obs, epais: 1.8 }, { y: fut(0.5), coul: COUL.mod, epais: 2.2 }],
      aires: [], xTicks: tk, yFmt: (vv, d) => fmt(vv, d) + NB + "$", yMin: 0,
      info: (i) => i < n0 ? `<b>${moisFr(passe[i].date)}</b><br>Observé : ${dol(passe[i].clean)}` : `<b>${moisFr(decaler(C.date_fin, i - n0 + 1))}</b> (${horizonTxt(i - n0)})<br>Médiane : ${dol(prix(0.5, i - n0))}<br>50 % entre ${fmt(prix(0.25, i - n0), 2)} et ${dol(prix(0.75, i - n0))}<br>90 % entre ${fmt(prix(0.05, i - n0), 2)} et ${dol(prix(0.95, i - n0))}` };
    // les aires sont tracées sur la partie future seulement : on complète par la valeur de départ
    const plein = (arr) => new Array(n0 - 1).fill(null).concat(arr);
    o.aires = [[0.05, 0.95, 0.14], [0.25, 0.75, 0.26]].map(([a, b, op]) => ({ bas: plein(ext(a)), haut: plein(ext(b)), coul: COUL.mod, op }));
    graphiqueMC(cont, o);
  }
  // Éventail : graphe générique, puis aires ajoutées sur la seule partie future
  function graphiqueMC(cont, o) {
    const aires = o.aires, ys = [];
    o.series.forEach((s) => s.y.forEach((v) => v != null && ys.push(v))); aires.forEach((a) => a.haut.forEach((v) => v != null && ys.push(v)));
    const y1 = Math.max(...ys) * 1.06;
    graphe(cont, Object.assign({}, o, { aires: [], yMin: 0, yMax: y1 }));
    const svg = cont.querySelector("svg"), W = +svg.getAttribute("width"), Hh = +svg.getAttribute("height");
    const X_ = (v) => 52 + (v - o.xMin) / (o.xMax - o.xMin) * (W - 64), Y_ = (v) => 10 + (y1 - v) / y1 * (Hh - 36);
    const premier = svg.querySelector("path");
    aires.forEach((a) => { const idx = []; a.haut.forEach((v, i) => v != null && idx.push(i)); let d = "";
      idx.forEach((i, j) => { d += (j ? "L" : "M") + X_(o.x[i]).toFixed(1) + "," + Y_(a.haut[i]).toFixed(1); });
      idx.slice().reverse().forEach((i) => { d += "L" + X_(o.x[i]).toFixed(1) + "," + Y_(a.bas[i]).toFixed(1); });
      svg.insertBefore(svgEl("path", { d: d + "Z", fill: a.coul, "fill-opacity": a.op }), premier); });
  }
  // redessin de G7 au redimensionnement
  addEventListener("resize", () => { clearTimeout(graphiqueMC._t); graphiqueMC._t = setTimeout(() => maj(), 160); });
  $$("[data-mc]").forEach((b) => b.addEventListener("click", () => { modeMC = b.dataset.mc; $$("[data-mc]").forEach((x) => x.setAttribute("aria-pressed", String(x === b))); maj(); }));

  // ---------------------------------------------------------------- 2022
  $("o-mod22").textContent = dol(R22.modele_dollars[11]); $("o-reel22").textContent = dol(R22.reel_dollars[11]); $("o-obs22").textContent = pct(obs22);
  const x22 = [0].concat(R22.mois.map((_, i) => i + 1)), reel = [R22.depart_dollars].concat(R22.reel_dollars), mod = [R22.depart_dollars].concat(R22.modele_dollars);
  const lab22 = ["décembre 2021"].concat(R22.mois.map(moisFr));
  dessiner($("g5"), { x: x22, hauteur: 260, series: [{ y: reel, coul: COUL.obs, epais: 2, points: true }, { y: mod, coul: COUL.mod, epais: 2, points: true }],
    xTicks: [0, 3, 6, 9, 12].map((v) => ({ v, label: v === 0 ? "déc. 21" : MC_[v - 1] })), yFmt: (v, d) => fmt(v, d) + NB + "$",
    info: (i) => `<b>${lab22[i]}</b><br>Observé : ${dol(reel[i])}<br>Modèle : ${dol(mod[i])}` });
  (function g6() {
    const ctr = R22.contributions_points, noms = [["surprise", "Non expliqué (surprises)", COUL.mod], ["dlnasdaq", "Nasdaq", COUL.nasdaq], ["passe_icln", "Passé d’ICLN", COUL.gris], ["constante", "Constante", COUL.gris], ["dlwti", "Pétrole", COUL.wti], ["dr10", "Taux", COUL.r10]];
    const maxi = Math.max(...noms.map(([k]) => Math.abs(ctr[k]))) * 1.1, tot = noms.reduce((a, [k]) => a + ctr[k], 0);
    $("g6").innerHTML = noms.map(([k, n, c]) => { const v = ctr[k], g = Math.min(50, 50 + 50 * v / maxi), w = Math.abs(50 * v / maxi);
      return `<div class="contrib"><span class="contrib-nom">${n}</span><div class="contrib-axe"><i class="contrib-barre" style="left:${g}%;width:${w}%;--c:${c}"></i></div><span class="contrib-val">${sgn(v)}${NB}${Math.abs(v) < 2 ? "point" : "points"}</span></div>`; }).join("") +
      `<div class="contrib"><span class="contrib-nom"><b>Total</b></span><div></div><span class="contrib-val">${sgn(tot)}${NB}points</span></div>`;
  })();

  // ---------------------------------------------------------------- navigation
  if ("IntersectionObserver" in window) {
    const liens = $$("#menu a"), vus = new Map();
    const io = new IntersectionObserver((es) => { es.forEach((e) => vus.set(e.target.id, e.isIntersecting ? e.intersectionRatio : 0));
      let best = null, r = 0; vus.forEach((v, k) => { if (v > r) { r = v; best = k; } });
      liens.forEach((a) => { const on = a.getAttribute("href") === "#" + best; a.setAttribute("aria-current", String(on));
        if (on) { const n = a.parentElement.parentElement, g = a.offsetLeft - n.clientWidth / 2 + a.offsetWidth / 2; n.scrollTo({ left: g, behavior: "auto" }); } }); }, { threshold: [0.1, 0.3, 0.6], rootMargin: "-60px 0px -35% 0px" });
    liens.forEach((a) => { const s = document.querySelector(a.getAttribute("href")); if (s) io.observe(s); });
    // bandeau mobile : visible quand le simulateur est à l'écran mais pas le résultat
    let simVu = false, resVu = true; const bandeau = $("bandeau-sim");
    const maj_b = () => { const on = simVu && !resVu; bandeau.classList.toggle("visible", on); bandeau.setAttribute("aria-hidden", String(!on)); };
    new IntersectionObserver((es) => { simVu = es[0].isIntersecting; maj_b(); }, { rootMargin: "-60px 0px 0px 0px" }).observe($("simulateur"));
    new IntersectionObserver((es) => { resVu = es[0].isIntersecting; maj_b(); }, { rootMargin: "-60px 0px 0px 0px" }).observe($("resultat-tete"));
  }

  // ---------------------------------------------------------------- départ : choc de taux du stress test (+1 point, 1 mois)
  if (!lireURL()) regler([0, 1, 0, 1]);
  window.__site = { maj, regler };
})();
