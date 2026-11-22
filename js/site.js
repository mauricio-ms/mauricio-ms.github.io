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

(function () {
  // Comments come from giscus (GitHub Discussions). Its iframe loads into
  // .giscus, configured by that element's data- attributes, and follows the
  // site's light/dark theme.
  var box = document.querySelector('.giscus');
  if (!box) return;
  var root = document.documentElement;
  var origin = 'https://giscus.app';
  function theme() {
    return root.dataset.theme === 'dark' ? 'dark' : 'light';
  }
  function sendTheme() {
    var frame = box.querySelector('iframe.giscus-frame');
    if (frame) {
      frame.contentWindow.postMessage({ giscus: { setConfig: { theme: theme() } } }, origin);
    }
  }
  var initial = theme();
  var script = document.createElement('script');
  Object.keys(box.dataset).forEach(function (key) {
    script.dataset[key] = box.dataset[key];
  });
  script.dataset.theme = initial;
  script.src = origin + '/client.js';
  script.crossOrigin = 'anonymous';
  script.async = true;
  box.after(script);
  new MutationObserver(sendTheme).observe(root, { attributes: true, attributeFilter: ['data-theme'] });
  // giscus messages the page once its iframe is up. A theme switched while
  // it was still loading is applied then.
  window.addEventListener('message', function ready(event) {
    if (event.origin !== origin) return;
    window.removeEventListener('message', ready);
    var frame = box.querySelector('iframe.giscus-frame');
    if (frame) frame.title = 'Comentários';
    if (theme() !== initial) sendTheme();
  });
})();
