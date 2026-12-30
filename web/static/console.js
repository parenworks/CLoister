(() => {
  const root = document.documentElement;
  const theme = value => { root.dataset.theme = value; };
  try { theme(localStorage.getItem('cloister-theme') || 'dark'); } catch {}
  document.addEventListener('click', event => {
    if (event.target.closest('.theme')) {
      theme(root.dataset.theme === 'light' ? 'dark' : 'light');
      try { localStorage.setItem('cloister-theme', root.dataset.theme); } catch {}
    }
    const menu = document.querySelector('.menu');
    if (menu && !event.target.closest('#sidebar')) {
      const open = !!event.target.closest('.menu') && !root.classList.contains('open');
      root.classList.toggle('open', open);
      menu.setAttribute('aria-expanded', String(open));
      if (open) document.querySelector('.nav-item[aria-current]')?.focus();
    }
  });
  document.addEventListener('keydown', e => {
    if (e.key === 'Escape' && root.classList.contains('open')) {
      const menu = document.querySelector('.menu');
      menu.click();
      menu.focus();
    }
  });
  // Live updates replace rows, so the filter is applied again after each one.
  const filter = () => {
    const input = document.querySelector('[data-filter]');
    if (!input) return;
    const query = input.value.trim().toLowerCase();
    document.querySelectorAll(input.dataset.filter).forEach(row => {
      row.hidden = !row.textContent.toLowerCase().includes(query);
    });
  };
  document.addEventListener('input', event => {
    if (event.target.matches('[data-filter]')) filter();
  });
  document.addEventListener('DOMContentLoaded', () => {
    const clock = document.querySelector('#utc');
    if (!clock) return;
    function tick() {
      clock.textContent = new Date().toISOString().slice(11, 19) + ' UTC';
      const stream = document.querySelector('#stream');
      const stamp = document.querySelector('#console')?.textContent;
      const live = stamp && Date.now() - lastUpdate < 15000 && navigator.onLine;
      stream.textContent = live ? 'Live' : 'Waiting';
      stream.classList.toggle('live', !!live);
      const uptime = document.querySelector('[data-uptime]');
      if (uptime) {
        const s = Number(uptime.dataset.uptime) + Math.floor((Date.now() - started) / 1000);
        uptime.textContent = `${Math.floor(s/86400)}d ${Math.floor(s/3600)%24}h ${Math.floor(s/60)%60}m`;
      }
    }
    let lastUpdate = 0;
    const started = Date.now();
    new MutationObserver(() => { lastUpdate = Date.now(); tick(); filter(); })
      .observe(document.getElementById('console'), {childList: true, characterData: true, subtree: true});
    tick();
    setInterval(tick, 1000);
  });
})();
