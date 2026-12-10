# =============================================================================
# JULSPECIAL för Shiny-appen: snöfall, ljusslinga i sidhuvudet, tomteluva på titeln,
# en tomte i pixelgrafik som cyklar förbi över skärmen och en gran med paket i sidfoten.
#
# Allt ritas i webbläsaren (CSS och JavaScript i en liten snutt), inga bildfiler behövs.
# Dekorationen ligger ovanpå sidan, fångar inga klick (pointer-events: none) och
# ändrar inte layouten. Den lilla knappen "Julspecial" nere till vänster slår av och på den,
# och valet sparas i webbläsaren. Den som har aktiverat "minska rörelse" i sitt system får inga animationer.
#
# Användning:
#   1. I global.R:   source("jul.R", encoding = "UTF-8")
#   2. I ui.R, inuti fluidPage(...):   julspecial()
#
# Som standard är den på 1 december till 6 januari. Tvinga på eller av med argumentet:
#   julspecial(aktiv = TRUE)     # alltid på (bra för att testa)
#   julspecial(aktiv = FALSE)    # helt borttagen
#   julspecial(startar_pa = TRUE) # på från början (standard är av, så att besökaren själv slår på den)
# Av och på utan att ändra koden: knappen "Julspecial" i sidans hörn.
# =============================================================================

# Är det jul? 1 december till 6 januari
jul_period <- function(datum = Sys.Date()) {
  m <- as.integer(format(datum, "%m")); d <- as.integer(format(datum, "%d"))
  m == 12 || (m == 1 && d <= 6)
}

julspecial <- function(aktiv = jul_period(),
                       snoflingor = 70,       # antal snöflingor (0 = ingen snö)
                       tomte = TRUE,          # tomten som cyklar över skärmen
                       ljusslinga = TRUE,     # blinkande lampor under sidhuvudet
                       gran = TRUE,           # gran och paket i sidfoten
                       startar_pa = FALSE) {  # FALSE: av från början, besökaren slår på den med knappen
  if (!isTRUE(aktiv)) return(NULL)

  # Inställningar skickas till JavaScript
  inst <- sprintf("{snoflingor: %d, tomte: %s, ljusslinga: %s, gran: %s, startarPa: %s}",
                  as.integer(snoflingor), tolower(isTRUE(tomte)), tolower(isTRUE(ljusslinga)), tolower(isTRUE(gran)),
                  tolower(isTRUE(startar_pa)))

  css <- "
    #jul-knapp { position: fixed; left: 12px; bottom: 12px; z-index: 10001; padding: 4px 12px; font-size: 12px;
      font-family: inherit; border: 2px solid #424242; border-radius: 0; background: #fff; color: #424242;
      cursor: pointer; box-shadow: 3px 3px 0 #424242; line-height: 1.4; }
    #jul-knapp:hover { background: #ffec9f; }
    #jul-knapp:focus-visible { outline: 3px solid #158daf; outline-offset: 2px; }
    /* Allt annat visas bara när julen är på */
    #jul-sno, .jul-tomte, .jul-ljus, .jul-gran, .jul-luva { display: none; }
    body.jul-pa #jul-sno { display: block; }
    body.jul-pa .jul-tomte { display: block; }
    body.jul-pa .jul-ljus, body.jul-pa .jul-gran { display: block; }
    body.jul-pa .jul-luva { display: inline-block; }
    #jul-sno { position: fixed; inset: 0; width: 100%; height: 100%; pointer-events: none; z-index: 10000; }
    .jul-tomte { position: fixed; bottom: 0; left: 0; z-index: 10000; pointer-events: none; }
    .jul-tomte-i { position: relative; image-rendering: pixelated; background-repeat: no-repeat; transform-origin: 50% 100%; }
    .jul-huvud { position: absolute; image-rendering: pixelated; background-repeat: no-repeat; }
    .jul-ljus { position: absolute; left: 0; right: 0; bottom: -9px; height: 10px; pointer-events: none; z-index: 2; }
    .jul-ljus i { position: absolute; top: 0; width: 6px; height: 8px; border-radius: 50% 50% 50% 50% / 30% 30% 70% 70%;
      animation: jul-blink 1.6s ease-in-out infinite; }
    .jul-ljus::before { content: ''; position: absolute; left: 0; right: 0; top: 0; height: 2px; background: #2f4f2f; opacity: .55; }
    @keyframes jul-blink { 0%, 100% { opacity: 1; } 50% { opacity: .3; } }
    .jul-gran { position: absolute; right: 56px; bottom: 100%; pointer-events: none; image-rendering: pixelated; background-repeat: no-repeat; }
    .jul-luva { vertical-align: middle; margin-right: 10px; image-rendering: pixelated; background-repeat: no-repeat; }
    #jul-notis { position: fixed; left: 12px; bottom: 58px; z-index: 10002; max-width: 270px; padding: 10px 28px 10px 12px;
      background: #fff5cc; color: #424242; border: 2px solid #424242; box-shadow: 3px 3px 0 #424242;
      font-size: 13px; line-height: 1.45; opacity: 0; transition: opacity .5s; pointer-events: none; }
    #jul-notis.jul-syns { opacity: 1; pointer-events: auto; }
    #jul-notis b { color: #c8102e; }
    #jul-notis button { position: absolute; top: 2px; right: 4px; border: 0; background: transparent; font-size: 18px;
      line-height: 1; cursor: pointer; color: #424242; padding: 2px 4px; }
    #jul-notis::after { content: ''; position: absolute; left: 24px; bottom: -10px; width: 0; height: 0;
      border-left: 8px solid transparent; border-right: 8px solid transparent; border-top: 8px solid #424242; }
    @media (prefers-reduced-motion: reduce) {
      #jul-notis { transition: none; }
      .jul-tomte { left: 24px; }
      .jul-ljus i { animation: none; }
    }
  "

  js <- paste0("
(function () {
  var INST = ", inst, ";
  var NYCKEL = 'jul_special_av';
  function lasa() { try { return localStorage.getItem(NYCKEL); } catch (e) { return null; } }
  function spara(v) { try { localStorage.setItem(NYCKEL, v); } catch (e) {} }
  var minskaRorelse = window.matchMedia && window.matchMedia('(prefers-reduced-motion: reduce)').matches;

  // ---- Pixelgrafik: ritas från textrader, en bokstav per pixel -------------------------------
  var PAL = { R: '#c8102e', W: '#ffffff', S: '#f1c9a5', K: '#2b2b2b', B: '#5a3a1e', G: '#2e7d32', L: '#1b5e20',
              Y: '#ffd378', O: '#e2a855', H: '#8edded', D: '#158daf', P: '#f8aab6', N: '#424242',
              M: '#a0693a', C: '#f1d9b5', A: '#d9b777',
              F: '#aab4bb', Q: '#8c1a2b', U: '#3a2812' };
  // kontur: true ritar en mörk kantlinje runt figuren, så att vitt (skägg) syns mot en ljus bakgrund
  function rita(rader, skala, kontur) {
    var pad = kontur ? 1 : 0, br = rader[0].length + 2 * pad, hj = rader.length + 2 * pad;
    var c = document.createElement('canvas'); c.width = br * skala; c.height = hj * skala;
    var x = c.getContext('2d');
    function fylld(r, i) { return r >= 0 && r < rader.length && i >= 0 && i < rader[r].length && !!PAL[rader[r].charAt(i)]; }
    if (kontur) {
      x.fillStyle = '#424242';
      for (var r = -1; r <= rader.length; r++) for (var i = -1; i <= rader[0].length; i++) {
        if (!fylld(r, i) && (fylld(r - 1, i) || fylld(r + 1, i) || fylld(r, i - 1) || fylld(r, i + 1)))
          x.fillRect((i + pad) * skala, (r + pad) * skala, skala, skala);
      }
    }
    for (var y = 0; y < rader.length; y++) for (var j = 0; j < rader[y].length; j++) {
      var t = rader[y].charAt(j); if (PAL[t]) { x.fillStyle = PAL[t]; x.fillRect((j + pad) * skala, (y + pad) * skala, skala, skala); }
    }
    return c;
  }
  // ---- Cyklande tomte: ritas i sidvy (tittar åt höger), en bildruta per steg i trampcykeln --------------------
  // Rutnätet (BR x HJ pixlar) byggs upp med små ritfunktioner. Cykeln ritas utan kontur och tomten med kontur,
  // och de läggs ihop så att tomtens vita skägg syns mot en ljus bakgrund men hjulen inte får en tjock kant.
  var BR = 28, HJ = 26;                         // rutnätets storlek
  var HJUL_R = 5, HJUL_Y = HJ - 1 - HJUL_R;     // hjulens radie och mittpunktens höjd (hjulen står på marken)
  var BAK_X = 6, FRAM_X = 22;                   // bakre och främre hjulets mittpunkt i sidled
  var VEV = [13, HJUL_Y + 1];                   // vevlagret, där pedalerna sitter
  var HOFT = [10, 12];                          // tomtens höft (på sadeln)
  var HUVUD_X = 9;                              // huvudets vänstra kant i rutnätet (huvudet ritas som ett eget lager)
  var STYRE = [20, 12];                         // där händerna håller i styret
  function nyttRutnat() { var g = []; for (var y = 0; y < HJ; y++) { var r = []; for (var x = 0; x < BR; x++) r.push('.'); g.push(r); } return g; }
  function sattPx(g, x, y, c) { x = Math.round(x); y = Math.round(y); if (x >= 0 && x < BR && y >= 0 && y < HJ) g[y][x] = c; }
  // tjock: 0 = en pixel bred linje, 1 = lägg även till pixeln till höger, 2 = lägg även till pixeln under
  function dragLinje(g, x0, y0, x1, y1, c, tjock) {
    x0 = Math.round(x0); y0 = Math.round(y0); x1 = Math.round(x1); y1 = Math.round(y1);
    var dx = Math.abs(x1 - x0), dy = -Math.abs(y1 - y0), sx = x0 < x1 ? 1 : -1, sy = y0 < y1 ? 1 : -1, fel = dx + dy;
    for (var n = 0; n < 200; n++) {
      sattPx(g, x0, y0, c);
      if (tjock === 1) sattPx(g, x0 + 1, y0, c);
      if (tjock === 2) sattPx(g, x0, y0 + 1, c);
      if (x0 === x1 && y0 === y1) break;
      var e2 = 2 * fel;
      if (e2 >= dy) { fel += dy; x0 += sx; }
      if (e2 <= dx) { fel += dx; y0 += sy; }
    }
  }
  function fyllRad(g, y, x0, x1, c) { for (var x = x0; x <= x1; x++) sattPx(g, x, y, c); }
  function stampla(g, rader, ox, oy) {     // lägger en liten mall i rutnätet ('.' lämnar rutan orörd)
    for (var y = 0; y < rader.length; y++) for (var x = 0; x < rader[y].length; x++) {
      var t = rader[y].charAt(x); if (t !== '.') sattPx(g, ox + x, oy + y, t);
    }
  }
  function ritaHjul(g, cx, cy, grader) {
    for (var dy = -HJUL_R - 1; dy <= HJUL_R + 1; dy++) for (var dx = -HJUL_R - 1; dx <= HJUL_R + 1; dx++) {
      var d = Math.sqrt(dx * dx + dy * dy);
      if (d >= HJUL_R - 0.6 && d < HJUL_R + 0.5) sattPx(g, cx + dx, cy + dy, 'N');
    }
    for (var k = 0; k < 4; k++) {             // fyra ekrar (åtta ändar) som snurrar
      var v = (grader + k * 45) * Math.PI / 180, ex = Math.cos(v) * (HJUL_R - 1), ey = Math.sin(v) * (HJUL_R - 1);
      dragLinje(g, cx - ex, cy - ey, cx + ex, cy + ey, 'F', 0);
    }
    sattPx(g, cx, cy, 'N');
  }
  // Benet: tvåledsbenet (lår + underben) räknas ut så att foten når pedalen och knät pekar framåt
  function ritaBen(g, fot, byxa, stovel) {
    var L1 = 6.5, L2 = 7, dx = fot[0] - HOFT[0], dy = fot[1] - HOFT[1], d = Math.sqrt(dx * dx + dy * dy);
    d = Math.min(d, L1 + L2 - 0.01);
    var a = (L1 * L1 - L2 * L2 + d * d) / (2 * d), h = Math.sqrt(Math.max(0, L1 * L1 - a * a));
    var mx = HOFT[0] + a * dx / d, my = HOFT[1] + a * dy / d, px = -dy / d, py = dx / d;
    if (px < 0) { px = -px; py = -py; }       // knät böjs framåt (åt höger)
    var knae = [mx + h * px, my + h * py];
    dragLinje(g, HOFT[0], HOFT[1], knae[0], knae[1], byxa, 1);
    dragLinje(g, knae[0], knae[1], fot[0], fot[1], byxa, 1);
    fyllRad(g, Math.round(fot[1]), Math.round(fot[0]) - 1, Math.round(fot[0]) + 2, stovel);   // stöveln på pedalen
    sattPx(g, Math.round(fot[0]) + 2, Math.round(fot[1]) - 1, stovel);
  }
  var TOMTE_HUVUD = [   // sidoprofil, tittar åt höger: mössa med tofs bakåt, vitt hår och skägg, näsa längst fram
    '..RRRR....',
    '.RRRRRR...',
    'WRRRRRRR..',
    '.WWWWWWWW.',
    '.WWSSSSS..',
    '.WWSSSKSS.',
    '.WWWWWWWW.',
    '..WWWWWWW.',
    '...WWWWW..'
  ];
  var TOMTE_HUVUD_FRAM = [   // tittar mot betraktaren
    '...RRRR...',
    '..RRRRRR..',
    '.RRRRRRRRW',
    '.WWWWWWWW.',
    '.WSSSSSSW.',
    '.WSKSSKSW.',
    '.WWWSSWWW.',
    '.WWWWWWWW.',
    '..WWWWWW..'
  ];
  function spegla(rader) { return rader.map(function (r) { return r.split('').reverse().join(''); }); }
  // riktning: 0 = tittar framåt (åt höger), 1 = tittar mot betraktaren, 2 = tittar bakåt (åt vänster)
  function huvudRuta(riktning, skala) {
    var r;
    if (riktning === 1) {
      r = TOMTE_HUVUD_FRAM.slice();
    } else {
      r = TOMTE_HUVUD.slice();
      if (riktning === 2) r = spegla(r);
    }
    return rita(r, skala, true);
  }
  // Kropp och cykel utan huvud. fas: 0-7 (vevens läge i steg om 45 grader), skala: pixelstorlek
  function cykelRuta(fas, skala) {
    var cykel = nyttRutnat(), tomte = nyttRutnat();
    var vinkel = fas * 45 * Math.PI / 180, vx = Math.cos(vinkel) * 3, vy = Math.sin(vinkel) * 3;
    var ped1 = [VEV[0] + vx, VEV[1] + vy], ped2 = [VEV[0] - vx, VEV[1] - vy];

    // --- Cykeln ---
    ritaHjul(cykel, BAK_X, HJUL_Y, fas * 22.5);
    ritaHjul(cykel, FRAM_X, HJUL_Y, fas * 22.5);
    var SADEL = [9, 13], STYRESTAV = [19, 12], GAFFEL = [20, 12];
    dragLinje(cykel, BAK_X, HJUL_Y, VEV[0], VEV[1], 'D', 0);                  // kedjestag
    dragLinje(cykel, BAK_X, HJUL_Y, SADEL[0], SADEL[1], 'D', 0);              // sadelstag
    dragLinje(cykel, SADEL[0], SADEL[1], VEV[0], VEV[1], 'D', 0);             // sadelrör
    dragLinje(cykel, SADEL[0], SADEL[1], STYRESTAV[0], STYRESTAV[1] + 1, 'D', 0);   // överrör
    dragLinje(cykel, STYRESTAV[0], STYRESTAV[1] + 3, VEV[0], VEV[1], 'D', 0); // nedrör
    dragLinje(cykel, GAFFEL[0] - 1, GAFFEL[1] + 1, FRAM_X, HJUL_Y, 'D', 0);   // framgaffel
    dragLinje(cykel, GAFFEL[0] - 1, GAFFEL[1] + 1, GAFFEL[0] - 1, GAFFEL[1] - 1, 'D', 0);   // styrstam
    fyllRad(cykel, GAFFEL[1] - 1, GAFFEL[0] - 2, GAFFEL[0] + 1, 'N');         // styret
    fyllRad(cykel, SADEL[1], SADEL[0] - 2, SADEL[0] + 1, 'N');                // sadeln
    fyllRad(cykel, SADEL[1] + 1, SADEL[0] - 1, SADEL[0], 'N');
    sattPx(cykel, FRAM_X + 1, 14, 'Y'); sattPx(cykel, FRAM_X + 2, 14, 'Y');   // framlykta
    dragLinje(cykel, VEV[0], VEV[1], ped1[0], ped1[1], 'N', 0);               // vevarmar
    dragLinje(cykel, VEV[0], VEV[1], ped2[0], ped2[1], 'N', 0);

    // --- Tomten ---
    ritaBen(tomte, ped2, 'Q', 'U');                                           // benet längst bort (mörkare)
    // kropp: rund mage med svart bälte och guldspänne
    fyllRad(tomte, 9,  11, 16, 'R');
    fyllRad(tomte, 10, 10, 17, 'R');
    fyllRad(tomte, 11, 9,  17, 'R');
    fyllRad(tomte, 12, 8,  17, 'N');                                         // bälte
    sattPx(tomte, 16, 12, 'Y'); sattPx(tomte, 17, 12, 'Y');
    fyllRad(tomte, 13, 8,  15, 'R');
    ritaBen(tomte, ped1, 'R', 'B');                                           // benet närmast
    dragLinje(tomte, 14, 9, STYRE[0], STYRE[1], 'R', 2);                      // armen fram mot styret
    sattPx(tomte, STYRE[0] + 1, STYRE[1], 'S'); sattPx(tomte, STYRE[0] + 1, STYRE[1] + 1, 'S');   // handen

    function rader(g) { return g.map(function (r) { return r.join(''); }); }
    var cb = rita(rader(cykel), skala, false), ct = rita(rader(tomte), skala, true);
    var c = document.createElement('canvas'); c.width = ct.width; c.height = ct.height;
    var x = c.getContext('2d'); x.drawImage(cb, skala, skala); x.drawImage(ct, 0, 0);
    return c;
  }
  var LUVA = [        // symmetrisk tomteluva: dusk i mitten, jämn trekant, bred vit kant
    '....WWW....',
    '....WWW....',
    '....RRR....',
    '...RRRRR...',
    '..RRRRRRR..',
    '.RRRRRRRRR.',
    'WWWWWWWWWWW'
  ];
  var GRAN = [
    '.....Y.....',
    '....GGG....',
    '...GGGGG...',
    '....GGG....',
    '...GGGGG...',
    '..GGGGGGG..',
    '...GGGGG...',
    '..GGGGGGG..',
    '.GGGGGGGGG.',
    '..GGGGGGG..',
    '.GGGGGGGGG.',
    'GGGGGGGGGGG',
    '.....BB....',
    '.....BB....',
    '..RRR.HHH..',
    '..RWR.HDH..',
    '..RRR.HHH..'
  ];
  // Prickar i granen (ljus och kulor): ritas ovanpå
  function granMedPrickar(skala) {
    var c = rita(GRAN, skala), x = c.getContext('2d');
    [[4,3,'#ffd378'],[6,5,'#f8aab6'],[3,7,'#8edded'],[7,9,'#ffd378'],[2,10,'#f8aab6'],[6,11,'#8edded']].forEach(function (p) {
      x.fillStyle = p[2]; x.fillRect(p[0] * skala, p[1] * skala, skala, skala);
    });
    return c;
  }

  function skapaKnapp() {
    var b = document.createElement('button'); b.id = 'jul-knapp'; b.type = 'button';
    function text() { b.textContent = document.body.classList.contains('jul-pa') ? 'Julspecial: på' : 'Julspecial: av'; }
    b.addEventListener('click', function () {
      var pa = !document.body.classList.contains('jul-pa');
      document.body.classList.toggle('jul-pa', pa); spara(pa ? '0' : '1'); text();
    });
    document.body.appendChild(b); text();
  }

  function snow() {
    if (!INST.snoflingor || minskaRorelse) return;
    var c = document.createElement('canvas'); c.id = 'jul-sno'; document.body.appendChild(c);
    var x = c.getContext('2d'), flingor = [], farger = ['#ffffff', '#b6f0fd', '#8edded', '#ffffff'];
    function storlek() { c.width = window.innerWidth; c.height = window.innerHeight; }
    storlek(); window.addEventListener('resize', storlek);
    for (var i = 0; i < INST.snoflingor; i++) flingor.push({
      x: Math.random() * c.width, y: Math.random() * c.height, s: 2 + Math.floor(Math.random() * 3) * 1.5,
      v: 0.4 + Math.random() * 0.9, f: Math.random() * 6.28, k: farger[i % farger.length] });
    function steg() {
      if (document.body.classList.contains('jul-pa') && !document.hidden) {
        x.clearRect(0, 0, c.width, c.height);
        flingor.forEach(function (f) {
          f.y += f.v; f.f += 0.02; f.x += Math.sin(f.f) * 0.4;
          if (f.y > c.height) { f.y = -4; f.x = Math.random() * c.width; }
          x.fillStyle = f.k; x.globalAlpha = 0.85;
          x.fillRect(Math.round(f.x), Math.round(f.y), f.s, f.s);    // fyrkantiga flingor, i pixelstil
          x.strokeStyle = 'rgba(21,141,175,.35)'; x.lineWidth = 1; x.strokeRect(Math.round(f.x) + .5, Math.round(f.y) + .5, f.s, f.s);
        });
        x.globalAlpha = 1;
      }
      requestAnimationFrame(steg);
    }
    requestAnimationFrame(steg);
  }

  // Tomten cyklar förbi åt höger med jämna mellanrum: ibland i lugn takt, ibland i rask fart.
  // Hjulen snurrar och benen trampar (åtta bildrutor per varv). Huvudet är ett eget lager: han tittar
  // då och då mot betraktaren eller bakåt över axeln.
  function tomteVandrar() {
    if (!INST.tomte) return;
    var skala = 4, FASER = 8;
    var rutor = [];                                          // kropp + cykel: åtta bildrutor
    for (var f = 0; f < FASER; f++) rutor.push(cykelRuta(f, skala));
    var br = rutor[0].width, hj = rutor[0].height;
    var blad = document.createElement('canvas'); blad.width = br * rutor.length; blad.height = hj;
    var x = blad.getContext('2d'); rutor.forEach(function (c, i) { x.drawImage(c, i * br, 0); });
    var huvuden = [];                                        // huvud: 0 framåt, 1 mot betraktaren, 2 bakåt
    for (var d = 0; d < 3; d++) huvuden.push(huvudRuta(d, skala));
    var hbr = huvuden[0].width, hhj = huvuden[0].height;
    var hblad = document.createElement('canvas'); hblad.width = hbr * huvuden.length; hblad.height = hhj;
    var hx = hblad.getContext('2d'); huvuden.forEach(function (c, i) { hx.drawImage(c, i * hbr, 0); });

    var yttre = document.createElement('div'); yttre.className = 'jul-tomte';
    var inre = document.createElement('div'); inre.className = 'jul-tomte-i';
    inre.style.width = br + 'px'; inre.style.height = hj + 'px';
    inre.style.backgroundImage = 'url(' + blad.toDataURL() + ')';
    inre.style.backgroundSize = (br * rutor.length) + 'px ' + hj + 'px';
    var hu = document.createElement('div'); hu.className = 'jul-huvud';
    hu.style.left = (HUVUD_X * skala) + 'px'; hu.style.top = '0px';
    hu.style.width = hbr + 'px'; hu.style.height = hhj + 'px';
    hu.style.backgroundImage = 'url(' + hblad.toDataURL() + ')';
    hu.style.backgroundSize = (hbr * huvuden.length) + 'px ' + hhj + 'px';
    inre.appendChild(hu); yttre.appendChild(inre); document.body.appendChild(yttre);
    function ruta(i) { inre.style.backgroundPosition = (-i * br) + 'px 0'; }
    function huvud(riktning) { hu.style.backgroundPosition = (-riktning * hbr) + 'px 0'; }
    ruta(0); huvud(0);

    if (minskaRorelse || !yttre.animate) return;   // stillastående tomte om rörelse är avstängd

    var timer = null, huvudTimer = null, pausTimer = null, anim = null;
    // Titta mot betraktaren (60 %) eller bakåt (40 %) en stund, titta sedan framåt igen
    function vridHuvud() {
      huvud(Math.random() < 0.6 ? 1 : 2);
      huvudTimer = setTimeout(function () {
        huvud(0);
        huvudTimer = setTimeout(vridHuvud, 2500 + Math.random() * 4500);
      }, 1100 + Math.random() * 900);
    }
    function passage() {
      var slump = Math.random(), tempo, tid;
      if (slump < 0.5) { tempo = 120; tid = 26000; }        // vanlig takt
      else if (slump < 0.8) { tempo = 160; tid = 36000; }   // lugn takt
      else { tempo = 80; tid = 16000; }                     // rask fart
      var i = 0;
      clearInterval(timer); clearTimeout(huvudTimer);
      timer = setInterval(function () { i = (i + 1) % FASER; ruta(i); }, tempo);
      ruta(0); huvud(0);
      huvudTimer = setTimeout(vridHuvud, 1500 + Math.random() * 2500);
      anim = yttre.animate([{ transform: 'translateX(' + (-br) + 'px)' }, { transform: 'translateX(' + (window.innerWidth + 10) + 'px)' }],
                           { duration: tid, easing: 'linear', fill: 'forwards' });
      anim.onfinish = function () {
        clearInterval(timer); clearTimeout(huvudTimer); ruta(0); huvud(0);
        yttre.style.visibility = 'hidden';
        // Paus 15-40 s innan tomten kommer tillbaka
        pausTimer = setTimeout(function () { yttre.style.visibility = ''; passage(); }, 15000 + Math.random() * 25000);
      };
    }
    // Stoppa allt och göm tomten (när julspecialen slås av)
    function stoppa() {
      if (anim) { anim.onfinish = null; anim.cancel(); anim = null; }
      clearInterval(timer); clearTimeout(huvudTimer); clearTimeout(pausTimer);
      yttre.style.visibility = 'hidden'; ruta(0); huvud(0);
    }
    // Starta en ny färd från vänsterkanten efter en kort väntan
    function starta(fordrojning) {
      stoppa();
      pausTimer = setTimeout(function () { yttre.style.visibility = ''; passage(); }, fordrojning);
    }
    // Slås julspecialen på med knappen börjar tomten om från sidan (annars dyker han upp mitt på skärmen),
    // och slås den av stannar han.
    var varPa = document.body.classList.contains('jul-pa');
    new MutationObserver(function () {
      var nuPa = document.body.classList.contains('jul-pa');
      if (nuPa === varPa) return;                      // någon annan klass på body ändrades
      varPa = nuPa;
      if (nuPa) starta(1000); else stoppa();
    }).observe(document.body, { attributes: true, attributeFilter: ['class'] });
    if (varPa) starta(2000); else stoppa();            // första färden 2 s efter sidladdning om julen redan är på
  }

  function ljusslinga() {
    var hu = document.querySelector('.rd-header'); if (!hu) return;
    if (getComputedStyle(hu).position === 'static') hu.style.position = 'relative';
    var g = document.createElement('div'); g.className = 'jul-ljus'; hu.appendChild(g);
    var farger = ['#c8102e', '#ffd378', '#8edded', '#54b798', '#f8aab6'];
    function fyll() {
      g.innerHTML = ''; var n = Math.max(8, Math.floor(hu.clientWidth / 34));
      for (var i = 0; i < n; i++) {
        var l = document.createElement('i'); l.style.left = ((i + 0.5) * 100 / n) + '%';
        l.style.top = (i % 2 ? 1 : 3) + 'px'; l.style.background = farger[i % farger.length];
        l.style.animationDelay = ((i % 5) * 0.3) + 's'; g.appendChild(l);
      }
    }
    fyll(); window.addEventListener('resize', fyll);
  }

  function luva() {
    var t = document.querySelector('.rd-header__title'); if (!t) return;
    var s = 5, c = rita(LUVA, s), e = document.createElement('span'); e.className = 'jul-luva';
    e.style.width = c.width + 'px'; e.style.height = c.height + 'px'; e.style.backgroundImage = 'url(' + c.toDataURL() + ')';
    t.insertBefore(e, t.firstChild);
  }

  function granIFoten() {
    if (!INST.gran) return;
    var f = document.querySelector('.rd-footer'); if (!f) return;
    if (getComputedStyle(f).position === 'static') f.style.position = 'relative';
    var s = 5, c = granMedPrickar(s), e = document.createElement('div'); e.className = 'jul-gran';
    e.style.width = c.width + 'px'; e.style.height = c.height + 'px'; e.style.backgroundImage = 'url(' + c.toDataURL() + ')';
    f.appendChild(e);
  }

  // Liten julnotis nere till vänster efter 15 s: att man kan slå av julkänslan med knappen. Visas en gång per
  // webbläsarsession och försvinner av sig själv efter 14 s (eller när man stänger den eller slår av julen).
  function notis() {
    var SETT = 'julspecial_notis_sett';
    try { if (sessionStorage.getItem(SETT) === '1') return; } catch (e) {}
    setTimeout(function () {
      if (!document.body.classList.contains('jul-pa')) return;
      var n = document.createElement('div'); n.id = 'jul-notis'; n.setAttribute('role', 'status'); n.setAttribute('aria-live', 'polite');
      n.innerHTML = '<b>God jul!</b> Vill du lämna julstämningen? Slå av den med knappen <b>Julspecial</b> här nere.';
      var x = document.createElement('button'); x.type = 'button'; x.setAttribute('aria-label', 'Stäng notisen'); x.textContent = '×';
      function stang() { n.classList.remove('jul-syns'); setTimeout(function () { if (n.parentNode) n.parentNode.removeChild(n); }, 600); }
      x.addEventListener('click', stang); n.appendChild(x); document.body.appendChild(n);
      document.getElementById('jul-knapp').addEventListener('click', stang);
      requestAnimationFrame(function () { n.classList.add('jul-syns'); });
      setTimeout(stang, 14000);
      try { sessionStorage.setItem(SETT, '1'); } catch (e) {}
    }, 15000);
  }

  function start() {
    // Sparat val i webbläsaren: '0' = besökaren har slagit på julen, '1' = har stängt av den.
    // Har besökaren inte valt något gäller standardläget (startar_pa i julspecial()).
    var sparat = lasa();
    document.body.classList.toggle('jul-pa', sparat === null ? !!INST.startarPa : sparat === '0');
    // Varje del körs för sig: ett fel i en del (som skrivs i webbläsarens konsol) stoppar inte de andra
    function sakert(namn, f) { try { f(); } catch (e) { if (window.console) console.warn('julspecial: ' + namn + ' misslyckades', e); } }
    sakert('knapp', skapaKnapp); sakert('snö', snow); sakert('tomte', tomteVandrar);
    if (INST.ljusslinga) sakert('ljusslinga', ljusslinga);
    sakert('luva', luva); sakert('gran', granIFoten); sakert('notis', notis);
  }
  if (document.readyState === 'loading') document.addEventListener('DOMContentLoaded', start); else start();
})();
")

  htmltools::tagList(
    htmltools::tags$style(htmltools::HTML(css)),
    htmltools::tags$script(htmltools::HTML(js))
  )
}
