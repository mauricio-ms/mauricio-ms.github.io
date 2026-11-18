(function () {
  // The header is fixed; once the page scrolls, it shrinks to a slimmer bar.
  var header = document.querySelector('.site-header');
  if (!header) return;
  function update() {
    header.classList.toggle('is-compact', window.scrollY > 10);
  }
  window.addEventListener('scroll', update, { passive: true });
  update();
})();

(function () {
  var root = document.documentElement;
  var button = document.querySelector('.theme-toggle');
  if (!button) return;
  function applyTheme(theme, persist) {
    theme = theme === 'dark' ? 'dark' : 'light';
    root.dataset.theme = theme;
    var label = theme === 'dark' ? 'Ativar tema claro' : 'Ativar tema escuro';
    button.setAttribute('aria-checked', theme === 'light' ? 'true' : 'false');
    button.title = label;
    button.hidden = false;
    if (persist) {
      try { localStorage.setItem('vidaem8bits-theme', theme); } catch (error) {}
    }
  }
  applyTheme(root.dataset.theme, false);
  button.addEventListener('click', function () {
    applyTheme(root.dataset.theme === 'dark' ? 'light' : 'dark', true);
  });
})();
