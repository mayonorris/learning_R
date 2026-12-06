# Vidéo « Observatoire du Golfe »

Cette vidéo de 45 secondes présente le fil narratif du cours, à savoir
l'Observatoire du Golfe, Sena et la mission Marchés du module 3. Elle est
muette, en format vertical (720 × 1280), et pèse environ 1,2 Mo. Le résultat
est publié dans `assets/videos/observatoire.mp4`, avec son image d'aperçu
`assets/videos/observatoire.jpg`.

L'Observatoire, Sena et l'ONG sont fictifs. Les avatars sont des
illustrations originales, rangées dans `assets/personnages/`.

## Refaire la vidéo

Il faut Python 3, Node.js avec Playwright (et son navigateur Chromium), ainsi
que ffmpeg.

```bash
python3 outils/video-observatoire/construire.py
node outils/video-observatoire/rendu.js
```

Le premier script écrit la page animée dans `outils/video-observatoire/_rendu/`,
dossier ignoré par git. Le second photographie la page 30 fois par seconde,
puis ffmpeg assemble les images en MP4, avec une piste audio vide pour qu'une
voix ou une musique puisse être ajoutée au montage. Le rendu prend moins d'une
minute.

L'image d'aperçu est tirée de la vidéo, à 3,4 secondes :

```bash
ffmpeg -ss 3.4 -i outils/video-observatoire/_rendu/observatoire.mp4 -frames:v 1 -vf scale=540:-1 -q:v 4 assets/videos/observatoire.jpg
```

## Modifier une scène

Les textes, les durées et les animations se trouvent dans `construire.py`.
Chaque scène a ses bornes dans `SCENES`, et chaque élément apparaît à
l'instant indiqué dans `rendre(t)`. Le code et les moyennes affichés sont ceux
du mini-projet 3.7, recalculés sur `data/prix_marches.csv`. Ils sont à
reprendre si les données du module changent.
