<img src="assets/logo/logo.svg" width="64" alt="">

# Learning R

Plateforme de formation à R en français, d'abord pour le Togo et le Bénin.

## Contenu

Le site est construit avec [Quarto](https://quarto.org). R tourne dans le
navigateur grâce à [webR](https://docs.r-wasm.org/webr/) et à l'extension
[quarto-live](https://github.com/r-wasm/quarto-live).

- `index.qmd`, `cursus.qmd` : accueil et catalogue des modules
- `progression.qmd`, `communaute.qmd` : ma progression, communauté et FAQ
- `classe.qmd` : suivi de la classe pour les enseignants, à partir des codes de
  reprise de leurs étudiants
- `modules/00-demarrer/` : module 0, 4 leçons
- `modules/01-initiation/` : module 1, 7 leçons
- `modules/02-structures/` : module 2, 7 leçons
- `modules/03-manipulation/` : module 3, 7 leçons (dplyr)
- `modules/04-manipulation-avancee/` : module 4, leçon 4.1 complète et pages
  d'aperçu des leçons Pro 4.2 à 4.8 ; les leçons Pro complètes sont dans un
  dépôt privé, hors de ce dépôt public
- `modules/05-textes/` : module 5 (stringr et regex), même organisation : leçon
  5.1 complète, aperçus des leçons Pro 5.2 à 5.7
- `suivi-evaluation/` : page du parcours métier Suivi-évaluation (avant / après,
  programme, accès Pro prévu) et sa leçon d'essai gratuite, sur l'export Kobo du
  module 4
- `data/` : jeux de données des leçons, données d'exemple inventées
- `_variables.yml` : lien du groupe WhatsApp, promotion datée (nom, premier jour,
  groupe) et formulaire « me prévenir », modifiables sans toucher aux pages
- `assets/theme.scss` : couleurs et typographie
- `assets/insecables.lua` : filtre Quarto qui rend insécables les espaces de la
  typographie française (après « et avant », :, ;, ?, !), pour qu'un signe ne
  parte jamais seul au début d'une ligne
- `assets/logo/` : logo (`logo.svg`, `logo-blanc.svg` pour la barre bleue), favicon
  et image d'aperçu des partages (`partage.png`)
- `assets/progression.html` : inclus dans chaque page ; progression et rythme de
  la semaine (stockés dans le navigateur), leçon validée par l'exercice réussi,
  bouton « Reprendre », rendez-vous dans l'agenda, code de reprise, attestation
  de fin de module, suivi de la classe, calendrier de la promotion, partage
  WhatsApp, erreurs R expliquées en français et événements anonymes de mesure
- `assets/mesure.html` : barre de mesure du test technique (voir
  [`SPIKE.md`](SPIKE.md)), à inclure dans une page pour refaire un test

## Rendre le site sur son ordinateur

Il faut Quarto, et R avec les packages knitr, rmarkdown, dplyr et stringr.

```bash
tmp="$(mktemp -d)" && (cd "$tmp" && quarto add r-wasm/quarto-live --no-prompt) && cp -r "$tmp/_extensions" .
quarto preview
```

L'extension s'installe hors du projet, puis se copie : lancée directement dans
le projet, `quarto add` échoue, car la leçon inclut déjà un fichier de
l'extension.

Le workflow `.github/workflows/publier.yml` fait la même chose sur GitHub et
publie le site sur GitHub Pages à chaque mise à jour de `main`.

## Scripts R

Les premiers exercices (`compute-mean.R`, `find-the_minimum.R`,
`matrices-product.R`, `simple.R`) serviront de matière aux leçons du module 1.
