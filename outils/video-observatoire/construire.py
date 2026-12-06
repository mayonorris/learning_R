#!/usr/bin/env python3
"""Construit la page animée de la vidéo « Observatoire du Golfe » (45 s).

La page contient six scènes, et la fonction JavaScript rendre(t) les place à
l'instant t, en secondes. rendu.js la photographie ensuite image par image.

    python3 construire.py [dossier]      # écrit dossier/video.html (_rendu par défaut)
"""
import re
import sys
from pathlib import Path

ICI = Path(__file__).resolve().parent
DEPOT = ICI.parents[1]
SORTIE = Path(sys.argv[1]) if len(sys.argv) > 1 else ICI / "_rendu"
SORTIE.mkdir(parents=True, exist_ok=True)

def lire(chemin):
    return (DEPOT / chemin).read_text(encoding="utf-8")

mayo = lire("assets/personnages/mayo.svg")
sena = lire("assets/personnages/sena.svg")
logo = lire("assets/logo/logo.svg")
logo_blanc = lire("assets/logo/logo-blanc.svg")

def inst(svg, suffixe, attrs=""):
    s = svg.replace('id="pagne"', f'id="pagne{suffixe}"').replace("url(#pagne)", f"url(#pagne{suffixe})")
    s = s.replace('<svg xmlns="http://www.w3.org/2000/svg"', f'<svg xmlns="http://www.w3.org/2000/svg" {attrs}', 1)
    s = re.sub(r"<title>.*?</title>", "", s)
    return s

def nb(s):  # espaces fines insécables avant ! ? et apostrophes typographiques
    return s.replace(" !", " !").replace(" ?", " ?").replace("'", "’")

MOIS = ["janv.", "févr.", "mars", "avr.", "mai", "juin"]
VAL = [246.25, 260.00, 268.75, 286.25, 305.00, 307.50]
CODE = [
    'prix <- read.csv("data/prix_marches.csv")',
    'evolution <- prix |>',
    '  mutate(mois = substr(date, 6, 7)) |>',
    '  filter(produit == "Maïs") |>',
    '  group_by(mois) |>',
    '  summarise(moyenne = mean(prix_fcfa_kg,',
    '                           na.rm = TRUE))',
]
# Courbe : 6 points dans un cadre de 280 x 200
X0, X1, Y0, Y1 = 30, 262, 170, 30
vmin, vmax = 240, 312
pts = [(X0 + i * (X1 - X0) / 5, Y0 - (v - vmin) / (vmax - vmin) * (Y0 - Y1)) for i, v in enumerate(VAL)]
poly = " ".join(f"{x:.1f},{y:.1f}" for x, y in pts)
points_svg = "".join(f'<circle class="pt" cx="{x:.1f}" cy="{y:.1f}" r="6" fill="#fff" stroke="#C2571A" stroke-width="4"/>' for x, y in pts)
lignes_tab = "".join(f"<tr><td>{m}</td><td>{round(v)}</td></tr>" for m, v in zip(MOIS, VAL))
code_html = "".join(f'<div class="cl" data-txt="{c.replace(chr(34), "&quot;")}"></div>' for c in CODE)

html = f"""<!doctype html><html lang="fr"><head><meta charset="utf-8"><style>
* {{ box-sizing: border-box; }}
html, body {{ margin: 0; width: 720px; height: 1280px; overflow: hidden; background: #EEF4FB; }}
body {{ font-family: system-ui, -apple-system, "Segoe UI", Roboto, "Noto Sans", sans-serif; color: #14233A; }}
.scene {{ position: absolute; inset: 0; visibility: hidden; }}
.abs {{ position: absolute; }}
.yeux {{ transform-box: fill-box; transform-origin: center; }}
.marque {{ position: absolute; left: 32px; top: 30px; display: flex; align-items: center; gap: 12px; font-size: 27px; font-weight: 700; z-index: 5; }}
.marque svg {{ width: 46px; height: 46px; }}
.bulle {{ background: #fff; border-radius: 28px; padding: 22px 28px; box-shadow: 0 2px 0 #D9E0EB; font-size: 38px; line-height: 1.3; }}
.bulle.queue-haut::before {{ content: ""; position: absolute; left: 50%; top: -22px; margin-left: -18px; border: 18px solid transparent; border-bottom: 24px solid #fff; border-top: 0; }}
.bulle.queue::after {{ content: ""; position: absolute; left: 50%; bottom: -22px; margin-left: -18px; border: 18px solid transparent; border-top: 24px solid #fff; border-bottom: 0; }}
/* Carte de l'Observatoire */
.titre {{ font-size: 54px; font-weight: 800; line-height: 1.12; }}
.sous {{ font-size: 32px; line-height: 1.35; color: #56647A; margin-top: 18px; }}
/* Téléphone */
.tel {{ left: 86px; top: 404px; width: 548px; height: 830px; border: 14px solid #14233A; border-radius: 52px; background: #EEF4FB; overflow: hidden; }}
.tel .entete {{ background: #276DC3; color: #fff; display: flex; align-items: center; gap: 16px; padding: 18px 22px; font-size: 24px; line-height: 1.25; }}
.tel .entete b {{ display: block; font-size: 29px; }}
.tel .entete .rond {{ width: 64px; height: 64px; border-radius: 50%; background: #EEF4FB; overflow: hidden; flex: none; }}
.fil {{ padding: 22px 20px; display: flex; flex-direction: column; gap: 16px; }}
.msg {{ background: #fff; border-radius: 24px 24px 24px 8px; padding: 14px 20px; max-width: 84%; font-size: 28px; line-height: 1.35; box-shadow: 0 2px 0 #D9E0EB; transform-origin: left bottom; }}
.msg.moi {{ align-self: flex-end; background: #FBEADF; border-radius: 24px 24px 8px 24px; transform-origin: right bottom; }}
.frappe {{ display: flex; gap: 8px; padding: 20px 22px; }}
.frappe i {{ width: 12px; height: 12px; border-radius: 50%; background: #8A97AB; display: block; }}
/* Code */
.legende {{ left: 40px; right: 40px; top: 112px; font-size: 36px; font-weight: 700; line-height: 1.3; }}
.editeur {{ left: 30px; top: 300px; width: 660px; background: #fff; border: 2px solid #D9E0EB; border-radius: 20px; overflow: hidden; }}
.editeur .barre {{ display: flex; justify-content: space-between; align-items: center; padding: 14px 18px; border-bottom: 2px solid #E9EEF5; font-size: 22px; font-weight: 700; }}
.executer {{ background: #276DC3; color: #fff; border-radius: 10px; padding: 8px 18px; font-size: 21px; }}
.code {{ background: #F4F1EC; margin: 16px; border-radius: 12px; padding: 16px 16px; min-height: 290px; font-family: "DejaVu Sans Mono", ui-monospace, monospace; font-size: 23px; line-height: 1.6; white-space: pre; }}
.curseur {{ display: inline-block; width: 9px; height: 20px; background: #276DC3; vertical-align: -3px; }}
.sortie {{ left: 30px; top: 740px; width: 660px; height: 410px; background: #fff; border: 2px solid #D9E0EB; border-radius: 20px; padding: 18px 20px; }}
.sortie table {{ border-collapse: collapse; font-size: 23px; }}
.sortie td, .sortie th {{ padding: 5px 14px; text-align: right; }}
.sortie th {{ font-size: 18px; color: #56647A; font-weight: 600; border-bottom: 2px solid #E9EEF5; }}
.sortie td:first-child, .sortie th:first-child {{ text-align: left; }}
.hausse {{ left: 30px; top: 1174px; width: 660px; text-align: center; font-size: 34px; font-weight: 800; color: #9C4313; }}
/* Mission accomplie */
.badge {{ left: 40px; top: 700px; width: 640px; background: #1E7B4F; color: #fff; border-radius: 30px; padding: 30px 20px; text-align: center; font-size: 48px; font-weight: 800; white-space: nowrap; }}
.badge span {{ display: inline-grid; place-items: center; width: 66px; height: 66px; border-radius: 50%; background: #fff; color: #1E7B4F; font-size: 44px; margin-right: 16px; vertical-align: -8px; }}
.statut {{ left: 40px; top: 872px; width: 640px; background: #fff; border-radius: 24px; padding: 24px 26px; text-align: center; font-size: 34px; line-height: 1.3; font-weight: 700; box-shadow: 0 2px 0 #CFE3D7; }}
.confetti {{ position: absolute; width: 14px; height: 22px; border-radius: 3px; }}
/* Fin */
.fin-marque {{ left: 0; right: 0; top: 120px; display: flex; justify-content: center; align-items: center; gap: 18px; color: #fff; font-size: 58px; font-weight: 800; }}
.fin-marque svg {{ width: 84px; height: 84px; }}
.adresse {{ left: 80px; right: 80px; top: 240px; text-align: center; background: #fff; color: #276DC3; border-radius: 99px; padding: 14px 10px; font-size: 31px; font-weight: 700; }}
.note {{ left: 40px; right: 40px; top: 326px; text-align: center; color: #DCE8F7; font-size: 22px; }}
</style></head><body>

<!-- 1. Mayo accueille -->
<div class="scene" id="s1">
  <div class="abs" style="left:-80px;top:690px;width:880px;height:880px;border-radius:50%;background:#DCE8F7"></div>
  <div class="abs" id="mayo1" style="left:95px;top:708px;width:530px">{inst(mayo, "m1", 'width="530" height="583"')}</div>
  <div class="abs bulle" id="b1a" style="left:40px;top:330px;width:640px;text-align:center;font-weight:700;font-size:44px">{nb("Bonjour, je suis Mayo.")}</div>
  <div class="abs bulle queue" id="b1b" style="left:40px;top:490px;width:640px;text-align:center">{nb("Avec Learning R, vous n'apprenez pas R dans le vide.")}</div>
</div>

<!-- 2. L'Observatoire du Golfe, entre Lomé et Cotonou -->
<div class="scene" id="s2" style="background:#F4F1EC">
  <svg class="abs" style="left:0;top:0" width="720" height="1280" viewBox="0 0 720 1280">
    <path d="M0 760C120 740 200 790 330 770C460 750 560 790 720 768L720 1280L0 1280Z" fill="#D6E6F7"/>
    <path d="M60 880q30-14 60 0t60 0M420 960q30-14 60 0t60 0M200 1080q30-14 60 0t60 0M500 1160q30-14 60 0t60 0" stroke="#fff" stroke-width="5" fill="none" stroke-linecap="round"/>
    <text x="360" y="1020" text-anchor="middle" font-size="34" font-style="italic" fill="#56647A">Golfe de Guinée</text>
    <mask id="revele"><path id="trajetMasque" d="M170 700C260 640 460 640 560 690" stroke="#fff" stroke-width="14" fill="none"/></mask>
    <path id="trajet" d="M170 700C260 640 460 640 560 690" stroke="#276DC3" stroke-width="6" stroke-dasharray="14 12" fill="none" stroke-linecap="round" mask="url(#revele)"/>
    <g id="ville1"><circle cx="170" cy="700" r="16" fill="#C2571A"/><circle cx="170" cy="700" r="7" fill="#fff"/>
      <text x="170" y="660" text-anchor="middle" font-size="36" font-weight="800" fill="#14233A">Lomé</text>
      <text x="170" y="742" text-anchor="middle" font-size="24" fill="#56647A">Togo</text></g>
    <g id="ville2"><circle cx="560" cy="690" r="16" fill="#C2571A"/><circle cx="560" cy="690" r="7" fill="#fff"/>
      <text x="560" y="650" text-anchor="middle" font-size="36" font-weight="800" fill="#14233A">Cotonou</text>
      <text x="560" y="732" text-anchor="middle" font-size="24" fill="#56647A">Bénin</text></g>
    <g transform="translate(365 560)"><g id="batiment">
      <g transform="translate(-70 -110)">
        <rect x="0" y="40" width="140" height="80" rx="8" fill="#fff" stroke="#14233A" stroke-width="5"/>
        <rect x="20" y="0" width="100" height="56" rx="8" fill="#276DC3"/>
        <path d="M34 42L56 26L76 34L104 14" stroke="#fff" stroke-width="6" fill="none" stroke-linecap="round" stroke-linejoin="round"/>
        <rect x="22" y="64" width="26" height="22" rx="3" fill="#DCE8F7"/><rect x="92" y="64" width="26" height="22" rx="3" fill="#DCE8F7"/>
        <rect x="56" y="78" width="28" height="42" rx="3" fill="#C2571A"/>
      </g>
    </g></g>
  </svg>
  <div class="abs" id="t2" style="left:48px;right:48px;top:150px">
    <div class="titre">{nb("Vous rejoignez l'Observatoire du Golfe")}</div>
    <div class="sous">{nb("Un observatoire de données imaginaire, entre Lomé et Cotonou.")}</div>
  </div>
</div>

<!-- 3. Sena confie la mission -->
<div class="scene" id="s3">
  <div class="abs" id="sena3" style="left:30px;top:96px;width:270px">{inst(sena, "s3", 'width="270" height="297"')}</div>
  <div class="abs" id="t3" style="left:316px;top:150px;width:380px">
    <div style="font-size:50px;font-weight:800">Sena</div>
    <div style="font-size:28px;line-height:1.3">{nb("Responsable de l'Observatoire")}</div>
    <div style="font-size:23px;color:#56647A;margin-top:6px">(personnage fictif)</div>
  </div>
  <div class="abs tel" id="tel">
    <div class="entete"><div class="rond">{inst(sena, "s3m", 'viewBox="110 40 180 240" width="64" height="64"').replace('viewBox="0 0 400 440" ', '')}</div><div><b>Sena</b>Observatoire du Golfe</div></div>
    <div class="fil">
      <div class="msg" id="m1">{nb("Bonjour ! Une ONG prépare la période de soudure.")}</div>
      <div class="msg" id="m2">{nb("Elle veut savoir comment le prix du maïs a évolué de janvier à juin.")}</div>
      <div class="msg" id="m3">{nb("Les relevés bruts viennent d'arriver. Je vous confie la mission.")}</div>
      <div class="msg moi" id="m4">{nb("Je m'en occupe !")}</div>
    </div>
    <div class="abs msg frappe" id="frappe" style="left:20px"><i></i><i></i><i></i></div>
  </div>
</div>

<!-- 4. Le code, le tableau et la courbe -->
<div class="scene" id="s4">
  <div class="abs legende" id="t4">{nb("Vous importez, nettoyez et résumez les relevés, directement dans votre navigateur.")}</div>
  <div class="abs editeur" id="editeur">
    <div class="barre"><span>Mini-projet 3.7</span><span class="executer" id="executer">▶ Exécuter</span></div>
    <div class="code" id="code">{code_html}</div>
  </div>
  <div class="abs" id="doigt" style="left:600px;top:330px;width:54px;height:54px;border-radius:50%;background:rgba(20,35,58,.25);border:4px solid #fff"></div>
  <div class="abs sortie" id="sortie">
    <div style="display:flex;gap:10px;align-items:flex-start">
      <table id="tab"><tr><th>mois</th><th>moyenne</th></tr>{lignes_tab}</table>
      <svg id="courbe" width="390" height="312" viewBox="0 0 300 240">
        <path d="M{X0} 20V{Y0}H{X1 + 10}" stroke="#C9D3E0" stroke-width="3" fill="none"/>
        <polyline id="ligne" points="{poly}" fill="none" stroke="#C2571A" stroke-width="6" stroke-linejoin="round" stroke-linecap="round"/>
        {points_svg}
        <text x="{X0}" y="{Y0 + 32}" font-size="20" fill="#56647A">janv.</text>
        <text x="{X1}" y="{Y0 + 32}" font-size="20" fill="#56647A" text-anchor="middle">juin</text>
        <g id="loupe"><circle cx="{pts[5][0]:.1f}" cy="{pts[5][1]:.1f}" r="24" fill="#FBEADF" fill-opacity=".45" stroke="#14233A" stroke-width="6"/>
          <path d="M{pts[5][0] + 17:.1f} {pts[5][1] + 17:.1f}l18 18" stroke="#14233A" stroke-width="8" stroke-linecap="round"/></g>
      </svg>
    </div>
    <div style="font-size:19px;color:#56647A;margin-top:12px">Prix moyen du maïs, en FCFA par kg (données d’exemple)</div>
  </div>
  <div class="abs hausse" id="hausse">+24,9% entre janvier et juin</div>
</div>

<!-- 5. Mission accomplie -->
<div class="scene" id="s5" style="background:#EEF7F1">
  <div class="abs" id="sena5" style="left:210px;top:150px;width:300px">{inst(sena, "s5", 'width="300" height="330"')}</div>
  <div class="abs bulle queue-haut" id="b5m" style="left:70px;top:512px;width:580px;text-align:center;font-size:34px">{nb("Merci ! Je transmets votre tableau à l'ONG.")}</div>
  <div id="confettis"></div>
  <div class="abs badge" id="badge"><span>✓</span>Mission accomplie</div>
  <div class="abs statut" id="statut">{nb("Vous rejoignez l'équipe des analystes de l'Observatoire.")}</div>
</div>

<!-- 6. Fin -->
<div class="scene" id="s6" style="background:#276DC3">
  <div class="abs fin-marque" id="fm">{logo_blanc}<span>Learning R</span></div>
  <div class="abs adresse" id="adresse">mayonorris.github.io/learning_R</div>
  <div class="abs note" id="note">{nb("L'Observatoire du Golfe, Sena et l'ONG sont fictifs.")}</div>
  <div class="abs" style="left:40px;top:790px;width:640px;height:640px;border-radius:50%;background:#3C7FD0"></div>
  <div class="abs" id="mayo6" style="left:150px;top:820px;width:420px">{inst(mayo, "m6", 'width="420" height="462"')}</div>
  <div class="abs bulle queue" id="b6" style="left:60px;top:440px;width:600px;text-align:center;font-weight:700">{nb("Les modules 0 à 3 sont gratuits. Votre mission vous attend.")}</div>
</div>

<div class="marque" id="marque">{logo}<span>Learning R</span></div>

<script>
const $ = id => document.getElementById(id);
const clamp = (x, a = 0, b = 1) => Math.min(b, Math.max(a, x));
const p = (t, s, d) => clamp((t - s) / d);
const eo = x => 1 - Math.pow(1 - x, 3);
const back = x => {{ const c1 = 1.70158, c3 = c1 + 1; return 1 + c3 * Math.pow(x - 1, 3) + c1 * Math.pow(x - 1, 2); }};
function vis(el, k, tr) {{ el.style.opacity = k; el.style.visibility = k > 0.001 ? "visible" : "hidden"; if (tr !== undefined) el.style.transform = tr; }}
function entre(el, t, s, d = 0.45, dy = 36) {{ const k = eo(p(t, s, d)); vis(el, k, "translateY(" + ((1 - k) * dy).toFixed(1) + "px)"); }}
function pop(el, t, s, d = 0.5) {{ const x = p(t, s, d); const k = x > 0 ? back(x) : 0; vis(el, clamp(x * 3), "scale(" + (0.6 + 0.4 * k).toFixed(3) + ")"); }}
function scene(el, t, a, b, f = 0.4) {{ const k = Math.min(a <= 0 ? 1 : p(t, a - f / 2, f), 1 - p(t, b - f / 2, f)); vis(el, k); }}
function cligne(conteneur, t, instants) {{
  const g = conteneur.querySelector(".yeux"); if (!g) return;
  const ferme = instants.some(s => t >= s && t < s + 0.14);
  g.style.transform = ferme ? "scaleY(0.12)" : "none";
}}
const SCENES = [["s1", 0, 6.6], ["s2", 6.6, 13.2], ["s3", 13.2, 23.4], ["s4", 23.4, 34.0], ["s5", 34.0, 39.6], ["s6", 39.6, 46]];
// Confettis : positions tirées d'un générateur fixe, pour un rendu identique à chaque fois.
let graine = 7; const alea = () => (graine = (graine * 16807) % 2147483647) / 2147483647;
const COULEURS = ["#C2571A", "#276DC3", "#F2994A", "#1E7B4F", "#E8B04A"];
const CONF = [];
for (let i = 0; i < 46; i++) {{
  const d = document.createElement("div"); d.className = "confetti"; d.style.background = COULEURS[i % 5];
  $("confettis").appendChild(d);
  CONF.push({{ d, x: alea() * 720, v: 380 + alea() * 380, r: alea() * 720, dx: (alea() - .5) * 140, s: 35.6 + alea() * 0.5 }});
}}
const lignesCode = Array.from(document.querySelectorAll(".cl"));
function rendre(t) {{
  SCENES.forEach(([id, a, b]) => scene($(id), t, a, b));
  vis($("marque"), 1 - p(t, 39.2, 0.4));
  // 1
  const k1 = eo(p(t, 0, 0.6));
  $("mayo1").style.transform = "translateY(" + ((1 - k1) * 60).toFixed(1) + "px) rotate(" + (Math.sin(t * 1.6) * 1.2).toFixed(2) + "deg)";
  cligne($("mayo1"), t, [2.1, 4.8]);
  entre($("b1a"), t, 0.6); entre($("b1b"), t, 2.4);
  // 2
  entre($("t2"), t, 6.6, 0.6);
  pop($("ville1"), t, 8.0); pop($("ville2"), t, 8.5);
  const tm = $("trajetMasque"); const L = tm.getTotalLength(); tm.style.strokeDasharray = L;
  tm.style.strokeDashoffset = (L * (1 - eo(p(t, 8.8, 1.4)))).toFixed(1);
  pop($("batiment"), t, 10.0, 0.6);
  ["ville1", "ville2", "batiment"].forEach(id => $(id).style.transformBox = "fill-box");
  ["ville1", "ville2", "batiment"].forEach(id => $(id).style.transformOrigin = "center");
  // 3
  entre($("sena3"), t, 13.1, 0.5, 0); $("sena3").style.transform = "translateX(" + ((1 - eo(p(t, 13.1, 0.5))) * -80).toFixed(1) + "px)";
  cligne($("sena3"), t, [15.2, 19.8]);
  entre($("t3"), t, 13.3);
  entre($("tel"), t, 13.2, 0.6, 80);
  const msgs = [["m1", 14.8], ["m2", 16.9], ["m3", 19.2], ["m4", 21.2]];
  msgs.forEach(([id, s]) => pop($(id), t, s, 0.4));
  // indicateur de frappe juste avant chaque message de Sena, à la place du message
  const fr = $("frappe"); let actif = null;
  [["m1", 14.1, 14.8], ["m2", 16.2, 16.9], ["m3", 18.5, 19.2]].forEach(([id, a, b]) => {{ if (t >= a && t < b) actif = id; }});
  if (actif) {{ const m = $(actif); fr.style.top = (m.offsetTop) + "px"; vis(fr, 1);
    Array.from(fr.children).forEach((c, i) => c.style.transform = "translateY(" + (-6 * Math.max(0, Math.sin(t * 9 - i * 0.9))).toFixed(1) + "px)"); }}
  else vis(fr, 0);
  // 4
  entre($("t4"), t, 23.3); entre($("editeur"), t, 23.5, 0.5);
  const debut = 24.5, parLigne = 0.5;
  lignesCode.forEach((l, i) => {{
    const txt = l.dataset.txt; const k = p(t, debut + i * parLigne, parLigne * 0.9);
    const n = Math.round(txt.length * k);
    const enCours = k > 0 && (k < 1 || (i === lignesCode.length - 1 && t < 28.3));
    l.innerHTML = "";
    l.appendChild(document.createTextNode(txt.slice(0, n) || "\\u200b"));
    if (enCours && Math.floor(t * 3) % 2 === 0) {{ const c = document.createElement("span"); c.className = "curseur"; l.appendChild(c); }}
  }});
  const doigt = $("doigt"); const kd = p(t, 28.2, 0.5);
  vis(doigt, kd > 0 && kd < 1 ? Math.sin(kd * Math.PI) : 0, "scale(" + (1.3 - 0.3 * kd).toFixed(2) + ")");
  $("executer").style.background = t >= 28.4 && t < 28.7 ? "#14233A" : "#276DC3";
  entre($("sortie"), t, 28.7, 0.5);
  Array.from($("tab").rows).forEach((r, i) => vis(r, i === 0 ? 1 : p(t, 28.9 + i * 0.12, 0.25)));
  const lg = $("ligne"); const LL = lg.getTotalLength(); lg.style.strokeDasharray = LL; lg.style.strokeDashoffset = (LL * (1 - eo(p(t, 29.6, 1.3)))).toFixed(1);
  Array.from(document.querySelectorAll(".pt")).forEach((c, i) => vis(c, p(t, 29.6 + i * 0.24, 0.2)));
  pop($("loupe"), t, 31.1, 0.5); $("loupe").style.transformBox = "fill-box"; $("loupe").style.transformOrigin = "center";
  pop($("hausse"), t, 31.6, 0.5);
  // 5
  entre($("sena5"), t, 33.9, 0.5); cligne($("sena5"), t, [37.4]);
  pop($("b5m"), t, 34.3, 0.45);
  pop($("badge"), t, 35.5, 0.6); entre($("statut"), t, 36.6, 0.5);
  CONF.forEach(c => {{ const u = t - c.s; if (u < 0 || t > 39.6) {{ c.d.style.display = "none"; return; }}
    c.d.style.display = "block"; c.d.style.left = (c.x + c.dx * u).toFixed(1) + "px"; c.d.style.top = (-30 + c.v * u).toFixed(1) + "px";
    c.d.style.transform = "rotate(" + (c.r + u * 400).toFixed(0) + "deg)"; }});
  // 6
  const k6 = eo(p(t, 39.5, 0.6));
  $("mayo6").style.transform = "translateY(" + ((1 - k6) * 80).toFixed(1) + "px) rotate(" + (Math.sin(t * 1.6) * 1.2).toFixed(2) + "deg)";
  cligne($("mayo6"), t, [42.6]);
  entre($("b6"), t, 40.0); entre($("fm"), t, 41.4); entre($("adresse"), t, 41.8); entre($("note"), t, 42.2);
}}
window.rendre = rendre;
rendre(0);
</script></body></html>"""
(SORTIE / "video.html").write_text(html, encoding="utf-8")
print("Page écrite :", SORTIE / "video.html")
