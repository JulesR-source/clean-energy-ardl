// Vérifications du site : lit les chiffres AFFICHÉS par le site
// et les écrit dans site/verifications.csv, que l'annexe A11 du rapport
// compare aux chiffres du script R. Facultatif : demande Node.js et Playwright
// (npm install playwright, puis npx playwright install chromium).
// Lancement depuis la racine du projet : node site/verifier_site.js
const { chromium } = require("playwright");
const path = require("path"), fs = require("fs");
(async () => {
  const navigateur = await chromium.launch();
  const page = await navigateur.newPage();
  await page.goto("file://" + path.resolve("site/index.html"));
  const lignes = await page.evaluate(() => {
    const txt = (s) => document.querySelector(s).textContent.trim();
    const regler = (p, t, n, h) => {
      for (const [id, v] of [["r-petrole", p], ["r-taux", t], ["r-nasdaq", n], ["r-horizon", h]]) {
        const e = document.getElementById(id); e.value = v; e.dispatchEvent(new Event("input"));
      }
      return txt("#o-total");
    };
    const ligne1pt = [...document.querySelectorAll("#t-stress-tab tbody tr")].find((tr) => /^\+1\spoint/.test(tr.cells[0].textContent));
    return [
      ["petrole_10_h12", regler(10, 0, 0, 12)],
      ["taux_1_h1", regler(0, 1, 0, 1)],
      ["nasdaq_10_h0", regler(0, 0, 10, 0)],
      ["rejouer_2022_modele", txt("#o-mod22")],
      ["rejouer_2022_reel", txt("#o-reel22")],
      ["rejouer_2022_variation", txt("#o-obs22")],
      ["stress_1pt_h1", ligne1pt.cells[2].textContent.trim()],
      ["stress_1pt_perte", ligne1pt.cells[ligne1pt.cells.length - 1].textContent.trim()]];
  });
  // Recette complète : les 10 cas de test du simulateur
  const cas = [[10,0,0,12],[0,1,0,1],[0,0,10,0],[0,1,0,3],[30,0,0,12],[0,0,-20,0],[-30,1,-20,3],[0,0,0,1],[-50,0,0,24],[0,-3,0,0]];
  const recette = [];
  for (const [i, c] of cas.entries()) recette.push(await page.evaluate(([i, c]) => {
    const txt = (s) => document.querySelector(s).textContent.trim();
    for (const [id, v] of [["r-petrole", c[0]], ["r-taux", c[1]], ["r-nasdaq", c[2]], ["r-horizon", c[3]]]) {
      const e = document.getElementById(id); e.value = v; e.dispatchEvent(new Event("input")); }
    const ic = document.getElementById("o-ic-phrase").hidden ? "aucun" : txt("#o-ic") + " (" + txt("#o-icp") + ")";
    return [i + 1, c.join(" ; "), txt("#o-total"), txt("#o-prix"), txt("#o-log"), ic, txt("#o-gain").replace(/^.*: /, "")];
  }, [i, c]));
  fs.writeFileSync("site/recette_10_cas.csv", ["cas,choc (petrole ; taux ; nasdaq ; h),effet,cours,points_log,intervalle,sur_10M"]
    .concat(recette.map((r) => r.map((x) => `"${x}"`).join(","))).join("\n") + "\n", "utf8");
  console.table(recette);
  const csv = ["test,affiche,verifie_le", ...lignes.map(([t, v]) => `${t},"${v}",${new Date().toISOString().slice(0, 10)}`)].join("\n");
  fs.writeFileSync("site/verifications.csv", csv + "\n", "utf8");
  console.log(csv);
  await navigateur.close();
})();
