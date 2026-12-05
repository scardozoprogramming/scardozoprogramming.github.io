/* One appearance preference for every local volleyball tool. */
(function (root, factory) {
  const api = factory();
  if (typeof module === 'object' && module.exports) module.exports = api;
  if (!root.document || root.VolleyTheme) return;

  const document = root.document;
  let storage;
  try { storage = root.localStorage; } catch {}
  function apply(theme) {
    document.documentElement.setAttribute('data-theme', theme);
    const meta = document.querySelector('meta[name="theme-color"]');
    if (meta) meta.setAttribute('content', theme === 'night' ? '#0c222b' : '#133c47');
    document.querySelectorAll('[data-theme-option]').forEach(button => {
      button.setAttribute('aria-pressed', String(button.dataset.themeOption === theme));
    });
  }
  const controller = api.createController({storage, apply});
  root.VolleyTheme = controller;

  document.querySelectorAll('.site-header,.volley-header').forEach(header => {
    if (header.querySelector('.theme-switch')) return;
    const controls = document.createElement('div');
    controls.className = 'theme-switch';
    controls.setAttribute('role', 'group');
    controls.setAttribute('aria-label', 'Aspecto de la página');
    controls.innerHTML = '<button type="button" data-theme-option="day" aria-label="Usar modo día" title="Usar modo día"><span class="theme-icon" aria-hidden="true">☀</span><span class="theme-name">Día</span></button><button type="button" data-theme-option="night" aria-label="Usar modo noche" title="Usar modo noche"><span class="theme-icon" aria-hidden="true">☾</span><span class="theme-name">Noche</span></button>';
    header.append(controls);
  });
  apply(controller.getTheme());
  document.addEventListener('click', event => {
    const button = event.target.closest('[data-theme-option]');
    if (!button) return;
    if (controller.setTheme(button.dataset.themeOption)) {
      root.dispatchEvent(new CustomEvent('volley:themechange', {detail:{theme:controller.getTheme()}}));
    }
  });
  root.addEventListener?.('storage', event => {
    if (event.key === api.STORAGE_KEY) controller.restoreTheme(event.newValue);
  });
})(typeof window === 'undefined' ? globalThis : window, function () {
  'use strict';
  const STORAGE_KEY = 'volley-theme';
  const valid = value => value === 'day' || value === 'night';
  function createController({storage, apply = () => {}} = {}) {
    let theme = 'day';
    try { const saved = storage?.getItem(STORAGE_KEY); if (valid(saved)) theme = saved; } catch {}
    apply(theme);
    return {
      getTheme: () => theme,
      setTheme(next) {
        if (!valid(next)) return false;
        theme = next;
        try { storage?.setItem(STORAGE_KEY, theme); } catch {}
        apply(theme);
        return true;
      },
      // Storage events synchronize another open page without rewriting storage.
      restoreTheme(value) { theme = valid(value) ? value : 'day'; apply(theme); }
    };
  }
  return {STORAGE_KEY, createController};
});
