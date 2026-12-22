'use strict';

const menu = document.querySelector('.menu-toggle');
const nav = document.querySelector('#nav');
const sections = [...nav.querySelectorAll('a[href^="#"]')].map((link) => ({
  link,
  section: document.getElementById(link.hash.slice(1)),
}));

function showMenu(open) {
  nav.classList.toggle('open', open);
  menu.setAttribute('aria-expanded', String(open));
  menu.setAttribute('aria-label', open ? menu.dataset.closeLabel : menu.dataset.openLabel);
}

menu.hidden = false;
menu.addEventListener('click', () => showMenu(menu.getAttribute('aria-expanded') === 'false'));
nav.addEventListener('click', (event) => {
  const link = event.target.closest('a');
  if (!link || menu.getAttribute('aria-expanded') !== 'true') return;
  showMenu(false);
  if (link.hash && link.getAttribute('href').startsWith('#')) {
    document.getElementById(link.hash.slice(1)).focus({ preventScroll: true });
  } else {
    menu.focus();
  }
});
document.addEventListener('keydown', (event) => {
  if (event.key === 'Escape' && menu.getAttribute('aria-expanded') === 'true') {
    showMenu(false);
    menu.focus();
  }
});

const linksBySection = new Map(sections.map(({ link, section }) => [section, link]));
let sectionLink = sections[0].link;
let activeLink;
let footerVisible = false;
let sectionObserver;

function markCurrent() {
  const next = footerVisible ? sections.at(-1).link : sectionLink;
  if (next === activeLink) return;
  activeLink?.removeAttribute('aria-current');
  next.setAttribute('aria-current', 'location');
  activeLink = next;
}

function observeSections() {
  sectionObserver?.disconnect();
  const headerLine = Math.min(145, Math.max(0, innerHeight - 5));
  const bottom = Math.max(0, innerHeight - headerLine - 5);
  sectionObserver = new IntersectionObserver((entries) => {
    const crossing = entries.filter(entry => entry.isIntersecting).at(-1);
    if (crossing) {
      sectionLink = linksBySection.get(crossing.target);
      markCurrent();
    }
  }, { rootMargin: `-${headerLine}px 0px -${bottom}px 0px` });
  for (const { section } of sections) sectionObserver.observe(section);
}

function markHash() {
  const match = sections.find(({ link }) => link.hash === location.hash);
  if (match) sectionLink = match.link;
  markCurrent();
}

for (const { section } of sections) section.tabIndex = -1;
addEventListener('hashchange', markHash);
markHash();
if ('IntersectionObserver' in window) {
  observeSections();
  addEventListener('resize', observeSections);
  const footerObserver = new IntersectionObserver(([entry]) => {
    footerVisible = entry.intersectionRatio >= .98;
    markCurrent();
  }, { threshold: .98 });
  footerObserver.observe(document.querySelector('footer'));
}

const filters = document.querySelector('#project-filters');
const compactFilters = document.querySelector('.compact-filters');
const select = document.querySelector('#project-discipline');
const cards = [...document.querySelectorAll('#project-grid article')];
const count = document.querySelector('#project-count');
filters.hidden = false;
compactFilters.hidden = false;
filters.addEventListener('click', (event) => {
  const control = event.target.closest('[data-filter]');
  if (control) filterProjects(control.dataset.filter);
});
select.addEventListener('change', () => filterProjects(select.value));

function filterProjects(choice) {
  select.value = choice;
  for (const button of filters.querySelectorAll('button')) {
    button.setAttribute('aria-pressed', String(button.dataset.filter === choice));
  }
  let projects = 0;
  let notebook = false;
  for (const card of cards) {
    const featured = choice === 'featured' && card.dataset.featured === 'true';
    const study = choice === 'exploracion' && card.dataset.study === 'true';
    const visible = choice === 'all' || featured || study || choice === card.dataset.category;
    card.hidden = !visible;
    if (visible && card.dataset.notebook === 'true') notebook = true;
    else if (visible) projects += 1;
  }
  const label = projects === 1 ? count.dataset.one : count.dataset.many;
  count.textContent = notebook && !projects
    ? count.dataset.notebookAlone
    : `${projects} ${label}${notebook ? ' ' + count.dataset.notebooks : ''}`;
}
