(function () {
  var root = document.documentElement;
  var button = document.querySelector('.theme-toggle');
  if (!button) return;
  function applyTheme(theme, persist) {
    theme = theme === 'light' ? 'light' : 'dark';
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
