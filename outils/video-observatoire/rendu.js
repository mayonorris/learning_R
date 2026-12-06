// Rend la page de construire.py image par image (30 i/s) et envoie les images à ffmpeg.
//   node rendu.js [page] [vidéo]   (par défaut : _rendu/video.html et _rendu/observatoire.mp4)
const { chromium } = require('playwright');
const { spawn } = require('child_process');
const path = require('path');
const PAGE = path.resolve(process.argv[2] || path.join(__dirname, '_rendu', 'video.html'));
const SORTIE = path.resolve(process.argv[3] || path.join(__dirname, '_rendu', 'observatoire.mp4'));
const DUREE = 45, IPS = 30;
(async () => {
  const b = await chromium.launch();
  const p = await b.newPage({ viewport: { width: 720, height: 1280 }, deviceScaleFactor: 1 });
  const err = []; p.on('pageerror', e => err.push(e.message));
  await p.goto('file://' + PAGE);
  const ff = spawn('ffmpeg', ['-y', '-loglevel', 'error', '-f', 'image2pipe', '-framerate', String(IPS), '-i', '-',
    '-f', 'lavfi', '-i', 'anullsrc=channel_layout=stereo:sample_rate=44100',
    '-c:v', 'libx264', '-preset', 'slow', '-crf', '24', '-pix_fmt', 'yuv420p', '-profile:v', 'high',
    '-c:a', 'aac', '-b:a', '32k', '-shortest', '-movflags', '+faststart', SORTIE], { stdio: ['pipe', 'inherit', 'inherit'] });
  const n = DUREE * IPS;
  for (let i = 0; i < n; i++) {
    await p.evaluate(t => rendre(t), i / IPS);
    const img = await p.screenshot({ type: 'png' });
    if (!ff.stdin.write(img)) await new Promise(r => ff.stdin.once('drain', r));
    if (i % 150 === 0) console.log('image', i, '/', n);
  }
  ff.stdin.end();
  await new Promise(r => ff.on('close', r));
  console.log('erreurs JS :', err.length ? err : 'aucune');
  await b.close();
})();
