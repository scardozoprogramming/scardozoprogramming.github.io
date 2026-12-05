/* Local, reversible translations. Scores, storage keys and input values stay intact. */
(function (root, factory) {
  const api = factory(root);
  if (typeof module === 'object' && module.exports) module.exports = api;
})(typeof window === 'undefined' ? globalThis : window, function (root) {
  'use strict';
  const normalize = value => String(value).replace(/\s+/g, ' ').trim();
  function createTranslator(packs) {
    const exact = new Map(), patterns = [];
    for (const pack of packs) {
      for (const [source, target] of Object.entries(pack.exact || {})) exact.set(normalize(source), target);
      patterns.push(...(pack.patterns || []));
    }
    function translate(value) {
      if (typeof value !== 'string' || !value.trim()) return value;
      const key = normalize(value), direct = exact.get(key);
      if (direct !== undefined) return value.replace(value.trim(), direct);
      let output = key;
      for (const [pattern, replacement] of patterns) {
        if (typeof replacement === 'function') output = output.replace(pattern, replacement);
        else output = output.replace(pattern, replacement);
      }
      output = exact.get(normalize(output)) ?? output;
      // Templates often separate a label from a number, punctuation or a participant.
      if (output === key) {
        const fragments = key.split(/( · |: |\n)/);
        output = fragments.map(part => exact.get(normalize(part)) ?? part).join('');
      }
      return output === key ? value : value.replace(value.trim(), output);
    }
    return translate;
  }
  if (!root.document) return {createTranslator};
  const document = root.document;
  const translate = createTranslator(root.VolleyI18nPacks || []);
  let language = 'es';
  try { language = root.localStorage.getItem('volley-language') === 'en' ? 'en' : 'es'; } catch {}
  const texts = new WeakMap(), attributes = new WeakMap();
  const attributeNames = ['aria-label', 'title', 'placeholder', 'alt'];
  const protectedNames = '#scoreNameA,#scoreNameB,.team-seed-list>span,.standings-table tbody tr>td:first-child,.match-row>span,.bracket-match:not(.pending-match) .bracket-scoreline>span,#matchSummary>div:nth-last-child(-n+2)>strong,.league-score-side h3,.league-score-side p,#leagueResults tbody th,.league-team-order-club h4,.league-set-history small,#leagueClubA option,#leagueClubB option,#leagueSubstitution select[name="side"] option,.data-table tbody td strong,.matrix tbody th,.matrix thead th:not(:first-child)';
  const excluded = element => element.closest('script,style,noscript,textarea,[translate="no"],[data-language],'+protectedNames);
  function translateText(node) {
    if (!node.parentElement || excluded(node.parentElement)) return;
    const prior = texts.get(node);
    const source = prior && node.nodeValue === prior.output ? prior.source : node.nodeValue;
    const output = language === 'en' ? translate(source) : source;
    texts.set(node, {source, output});
    if (node.nodeValue !== output) node.nodeValue = output;
  }
  function translateAttributes(element) {
    if (excluded(element)) return;
    let records = attributes.get(element);
    if (!records) { records = {}; attributes.set(element, records); }
    for (const name of attributeNames) {
      const value = element.getAttribute(name);
      if (value === null) continue;
      const prior = records[name], source = prior && value === prior.output ? prior.source : value;
      const output = language === 'en' ? translate(source) : source;
      records[name] = {source, output};
      if (value !== output) element.setAttribute(name, output);
    }
  }
  function translateTree(start) {
    if (start.nodeType === 3) { translateText(start); return; }
    if (start.nodeType !== 1 && start.nodeType !== 9) return;
    if (start.nodeType === 1) {
      if (excluded(start)) return;
      translateAttributes(start);
    }
    const walker = document.createTreeWalker(start, 5, {
      acceptNode(node) {
        if (node.nodeType === 1 && excluded(node)) return 2;
        return 1;
      }
    });
    let node;
    while ((node = walker.nextNode())) {
      if (node.nodeType === 3) translateText(node); else translateAttributes(node);
    }
  }
  const pending = new Set(); let scheduled = false;
  const observeOptions = {subtree:true, childList:true, characterData:true, attributes:true, attributeFilter:attributeNames};
  const observer = new MutationObserver(records => {
    for (const record of records) {
      if (record.type === 'childList') for (const node of record.addedNodes) pending.add(node);
      else pending.add(record.target);
    }
    if (!scheduled && pending.size) { scheduled = true; queueMicrotask(flush); }
  });
  function flush() {
    scheduled = false; observer.disconnect();
    for (const node of pending) if (node.isConnected) translateTree(node);
    pending.clear(); observer.observe(document.documentElement, observeOptions);
  }
  function updateLanguageButtons() {
    document.documentElement.lang = language;
    document.querySelectorAll('[data-language]').forEach(button => button.setAttribute('aria-pressed', String(button.dataset.language === language)));
  }
  function setLanguage(next) {
    if (!['es','en'].includes(next)) return;
    language = next;
    try { root.localStorage.setItem('volley-language', language); } catch {}
    observer.disconnect(); translateTree(document.documentElement); pending.clear();
    updateLanguageButtons(); observer.observe(document.documentElement, observeOptions);
    root.dispatchEvent(new CustomEvent('volley:languagechange', {detail:{language}}));
  }
  const api = {createTranslator, t:value => language === 'en' ? translate(value) : value, setLanguage, get language(){return language;}};
  root.VolleyI18n = api;
  // Dialogs also follow the language selected in the interface.
  for (const name of ['alert','confirm','prompt']) if (typeof root[name] === 'function') {
    const original = root[name].bind(root);
    root[name] = (message, ...args) => original(api.t(message), ...args);
  }
  document.querySelectorAll('.site-header,.volley-header').forEach(header => {
    const controls = document.createElement('div'); controls.className = 'language-switch';
    controls.setAttribute('role','group'); controls.setAttribute('aria-label','Idioma');
    controls.innerHTML = '<button type="button" data-language="es" lang="es" aria-label="ES — Español">ES</button><button type="button" data-language="en" lang="en" aria-label="EN — English">EN</button>';
    header.append(controls);
  });
  document.addEventListener('click', event => {
    const button = event.target.closest('[data-language]');
    if (button) setLanguage(button.dataset.language);
    const link = event.target.closest('a[href^="#"]');
    if (link) {
      let target; try { target = document.getElementById(decodeURIComponent(link.hash.slice(1))); } catch {}
      if (target) for (let parent = target; parent; parent = parent.parentElement) if (parent.tagName === 'DETAILS') parent.open = true;
    }
  });
  setLanguage(language);
  return api;
});
