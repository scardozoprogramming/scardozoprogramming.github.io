(() => {
  const root = document.documentElement;
  const toggle = document.getElementById('langToggle');
  const storageKeys = ['scardozo_case_lang', 'language'];
  const attributes = ['aria-label', 'alt', 'href'];
  const bindings = attributes.flatMap(attribute =>
    [...document.querySelectorAll(`[data-case-${attribute}-en]`)].map(element => ({
      element, attribute,
      es: element.getAttribute(attribute),
      en: element.getAttribute(`data-case-${attribute}-en`)
    }))
  );
  const originalTitle = document.title;
  let language = 'es';
  try {
    language = storageKeys.map(key => localStorage.getItem(key))
      .find(value => value === 'es' || value === 'en') || language;
  } catch {}

  function applyLanguage() {
    root.lang = language;
    root.classList.add('case-localized');
    for (const binding of bindings) {
      binding.element.setAttribute(binding.attribute, binding[language]);
    }
    const heading = document.querySelector('main h1');
    const translatedHeading = heading.querySelector(`[data-case-locale="${language}"]`);
    document.title = translatedHeading
      ? `${translatedHeading.textContent} | SCARDOZO PROGRAMMING`
      : originalTitle;
    toggle.textContent = language === 'es' ? 'English' : 'Español';
    toggle.lang = language === 'es' ? 'en' : 'es';
    toggle.setAttribute('aria-label', language === 'es' ? 'Change language to English' : 'Cambiar idioma a español');
    toggle.hidden = false;
  }

  if (location.hash === '#english') {
    language = 'en';
    history.replaceState(history.state, '', '#case-overview');
    document.getElementById('case-overview').scrollIntoView();
  }
  applyLanguage();

  toggle.addEventListener('click', () => {
    const visibleSection = [...document.querySelectorAll('main section[id], #case-overview')]
      .find(section => section.getBoundingClientRect().bottom > 120 && section.getClientRects().length);
    const top = visibleSection?.getBoundingClientRect().top;
    language = language === 'es' ? 'en' : 'es';
    try { storageKeys.forEach(key => localStorage.setItem(key, language)); } catch {}
    applyLanguage();
    if (top !== undefined) window.scrollBy(0, visibleSection.getBoundingClientRect().top - top);
  });
})();
