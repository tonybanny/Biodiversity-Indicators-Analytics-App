/* =========================================================================
   app.js — homepage animation, counters, rotator, guided tour, shortcuts
   Respects prefers-reduced-motion. No external dependencies.
   ========================================================================= */
(function () {
  const reduce = window.matchMedia && window.matchMedia('(prefers-reduced-motion: reduce)').matches;

  /* ---------- Hero: living ecological network ---------- */
  function startHero() {
    const canvas = document.getElementById('hero-canvas');
    if (!canvas || canvas.dataset.started) return;
    canvas.dataset.started = '1';
    const ctx = canvas.getContext('2d');
    const palette = ['#2FA36B', '#56B4E9', '#E9C46A', '#0072B2', '#CC79A7', '#009E73', '#ffffff'];
    let W, H, nodes = [], mouse = { x: -999, y: -999 };
    const DPR = Math.min(window.devicePixelRatio || 1, 2);
    function resize() {
      const r = canvas.getBoundingClientRect();
      W = r.width; H = r.height;
      canvas.width = W * DPR; canvas.height = H * DPR; ctx.setTransform(DPR, 0, 0, DPR, 0, 0);
      const n = Math.round(Math.min(130, (W * H) / 9000));
      nodes = Array.from({ length: n }, (_, i) => ({
        x: Math.random() * W, y: Math.random() * H,
        vx: (Math.random() - 0.5) * 0.35, vy: (Math.random() - 0.5) * 0.35,
        r: 1.2 + Math.random() * 2.6, c: palette[i % palette.length], p: Math.random() * Math.PI * 2
      }));
    }
    resize();
    window.addEventListener('resize', resize);
    canvas.parentElement.addEventListener('mousemove', e => { const r = canvas.getBoundingClientRect(); mouse.x = e.clientX - r.left; mouse.y = e.clientY - r.top; });
    canvas.parentElement.addEventListener('mouseleave', () => { mouse.x = mouse.y = -999; });
    function frame(t) {
      ctx.clearRect(0, 0, W, H);
      for (let i = 0; i < nodes.length; i++) {
        const a = nodes[i];
        if (!reduce) { a.x += a.vx; a.y += a.vy; }
        if (a.x < 0 || a.x > W) a.vx *= -1;
        if (a.y < 0 || a.y > H) a.vy *= -1;
        const dxm = a.x - mouse.x, dym = a.y - mouse.y, dm = Math.hypot(dxm, dym);
        if (dm < 120 && !reduce) { a.x += dxm / dm * 0.8; a.y += dym / dm * 0.8; }
        for (let j = i + 1; j < nodes.length; j++) {
          const b = nodes[j], d = Math.hypot(a.x - b.x, a.y - b.y);
          if (d < 115) {
            ctx.strokeStyle = 'rgba(190,240,215,' + (0.22 * (1 - d / 115)).toFixed(3) + ')';
            ctx.lineWidth = 0.7; ctx.beginPath(); ctx.moveTo(a.x, a.y); ctx.lineTo(b.x, b.y); ctx.stroke();
          }
        }
        const pulse = reduce ? 1 : 1 + 0.35 * Math.sin(t / 900 + a.p);
        ctx.beginPath(); ctx.fillStyle = a.c; ctx.globalAlpha = 0.85;
        ctx.arc(a.x, a.y, a.r * pulse, 0, Math.PI * 2); ctx.fill(); ctx.globalAlpha = 1;
      }
      if (!reduce) requestAnimationFrame(frame);
    }
    requestAnimationFrame(frame);
  }

  /* ---------- Animated counters ---------- */
  function animateCounters(root) {
    (root || document).querySelectorAll('.stat-num[data-target]').forEach(el => {
      if (el.dataset.done) return; el.dataset.done = '1';
      const target = +el.dataset.target, suffix = el.dataset.suffix || '';
      const fmt = v => Math.round(v).toLocaleString() + suffix;
      if (reduce) { el.textContent = fmt(target); return; }
      const t0 = performance.now(), dur = 1600;
      (function tick(now) {
        const p = Math.min(1, (now - t0) / dur), e = 1 - Math.pow(1 - p, 3);
        el.textContent = fmt(target * e);
        if (p < 1) requestAnimationFrame(tick);
      })(t0);
    });
  }

  /* ---------- Rotating hero phrase ---------- */
  const phrases = ['analyse real data for 250 countries.', 'track the 30x30 target.', 'test policy impacts.', 'forecast with honest uncertainty.',
                   'map hotspots of risk.', 'bring your own data.', 'publish cited reports in one click.', 'teach with real case studies.'];
  function startRotator() {
    const el = document.getElementById('hero-rotator');
    if (!el || el.dataset.started || reduce) return;
    el.dataset.started = '1'; let i = 0;
    setInterval(() => { el.classList.add('out'); setTimeout(() => { i = (i + 1) % phrases.length; el.textContent = phrases[i]; el.classList.remove('out'); }, 350); }, 3200);
  }

  /* ---------- Guided tour (accessible, no dependency) ---------- */
  let tour = null;
  function endTour() {
    if (!tour) return;
    tour.overlay.remove(); tour.pop.remove(); document.removeEventListener('keydown', tour.keys);
    if (tour.prevFocus) tour.prevFocus.focus(); tour = null;
  }
  function showStep(k) {
    const steps = tour.steps; if (k < 0 || k >= steps.length) return endTour();
    tour.k = k; const s = steps[k];
    if (s.tab && window.Shiny) Shiny.setInputValue('tour_tab', s.tab, { priority: 'event' });
    setTimeout(() => {
      let el = document.querySelector(s.sel);
      if (el && el.offsetParent === null) el = null;
      const box = el ? el.getBoundingClientRect() : { top: window.innerHeight / 2 - 40, left: window.innerWidth / 2 - 150, width: 300, height: 80 };
      if (el) el.scrollIntoView({ block: 'center', behavior: reduce ? 'auto' : 'smooth' });
      setTimeout(() => {
        const b = el ? el.getBoundingClientRect() : box, pad = 8;
        Object.assign(tour.overlay.style, { top: (b.top - pad) + 'px', left: (b.left - pad) + 'px', width: (b.width + 2 * pad) + 'px', height: (b.height + 2 * pad) + 'px' });
        tour.pop.innerHTML = '<div class="tour-step">Step ' + (k + 1) + ' of ' + steps.length + '</div><h4 id="tour-title">' + s.title + '</h4><p>' + s.text +
          '</p><div class="tour-btns"><button class="btn btn-sm btn-outline-secondary" data-a="close">Close</button>' +
          (k > 0 ? '<button class="btn btn-sm btn-outline-primary" data-a="prev">Back</button>' : '') +
          '<button class="btn btn-sm btn-primary" data-a="next">' + (k === steps.length - 1 ? 'Finish' : 'Next') + '</button></div>';
        const top = Math.min(window.innerHeight - 220, b.bottom + 14), left = Math.max(12, Math.min(window.innerWidth - 360, b.left));
        Object.assign(tour.pop.style, { top: top + 'px', left: left + 'px' });
        tour.pop.querySelector('[data-a="next"]').focus();
      }, reduce ? 0 : 350);
    }, s.tab ? 450 : 0);
  }
  function startTour(steps) {
    endTour();
    const overlay = document.createElement('div'); overlay.className = 'tour-spot';
    const pop = document.createElement('div'); pop.className = 'tour-pop'; pop.setAttribute('role', 'dialog'); pop.setAttribute('aria-modal', 'true'); pop.setAttribute('aria-labelledby', 'tour-title');
    document.body.appendChild(overlay); document.body.appendChild(pop);
    pop.addEventListener('click', e => { const a = e.target.getAttribute('data-a'); if (a === 'next') showStep(tour.k + 1); if (a === 'prev') showStep(tour.k - 1); if (a === 'close') endTour(); });
    const keys = e => { if (e.key === 'Escape') endTour(); if (e.key === 'ArrowRight') showStep(tour.k + 1); if (e.key === 'ArrowLeft') showStep(tour.k - 1); };
    document.addEventListener('keydown', keys);
    tour = { steps, overlay, pop, keys, k: 0, prevFocus: document.activeElement };
    showStep(0);
  }

  /* ---------- Shiny hooks ---------- */
  document.addEventListener('DOMContentLoaded', () => { startHero(); startRotator(); });
  $(document).on('shiny:connected', () => {
    Shiny.addCustomMessageHandler('start-tour', steps => startTour(steps));
  });
  $(document).on('shiny:value', e => { if (e.name === 'home-stats') setTimeout(() => animateCounters(), 50); });
  $(document).on('shown.bs.tab', () => { window.dispatchEvent(new Event('resize')); });

  // Ctrl/Cmd + Enter sends the AI question
  $(document).on('keydown', '#ai-q', e => { if ((e.ctrlKey || e.metaKey) && e.key === 'Enter') { $('#ai-send').click(); } });
  // Home module cards: keyboard support is native (they are <button>s)
})();
