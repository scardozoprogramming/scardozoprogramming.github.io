'use strict';
const nav=document.querySelector('#nav'), toggle=document.querySelector('.menu-toggle');
function closeMenu(){nav.classList.remove('open');toggle.setAttribute('aria-expanded','false');toggle.setAttribute('aria-label','Abrir menú');}
toggle.addEventListener('click',()=>{const open=nav.classList.toggle('open');toggle.setAttribute('aria-expanded',String(open));toggle.setAttribute('aria-label',open?'Cerrar menú':'Abrir menú');});
nav.addEventListener('click',e=>{if(e.target.closest('a'))closeMenu();});
document.addEventListener('keydown',e=>{if(e.key==='Escape'&&nav.classList.contains('open')){closeMenu();toggle.focus();}});
const links=[...nav.querySelectorAll('a[href^="#"]')];
const sections=links.map(a=>document.querySelector(a.getAttribute('href'))).filter(Boolean);
let pending=false;function updateNav(){pending=false;let current=sections[0];for(const s of sections){if(s.getBoundingClientRect().top<=145)current=s;}if(window.innerHeight+window.scrollY>=document.documentElement.scrollHeight-4)current=sections.at(-1);links.forEach(a=>{if(a.hash==='#'+current.id)a.setAttribute('aria-current','location');else a.removeAttribute('aria-current');});}
window.addEventListener('scroll',()=>{if(!pending){pending=true;requestAnimationFrame(updateNav);}}, {passive:true});window.addEventListener('resize',updateNav);window.addEventListener('hashchange',updateNav);updateNav();document.querySelector('#year').textContent=new Date().getFullYear();
const projects=Array.isArray(window.PORTFOLIO_PROJECTS)?window.PORTFOLIO_PROJECTS.filter(p=>p&&p.title&&p.category&&p.image):[];
const grid=document.querySelector('#project-grid'), filters=document.querySelector('#project-filters'),dialog=document.querySelector('#project-dialog'),content=document.querySelector('#dialog-content');let lastTrigger;
function el(tag,cls,txt){const n=document.createElement(tag);if(cls)n.className=cls;if(txt)n.textContent=txt;return n;}
function showProject(project, trigger, piece) {
  lastTrigger = trigger;
  content.replaceChildren();
  const heading = el('h2', '', piece?.title || project.title);
  heading.id = 'dialog-title';
  content.append(heading, el('p', 'muted', [piece && project.title, project.category, project.date, project.type].filter(Boolean).join(' · ')));
  const roles = piece?.role ? [piece.role] : project.roles;
  if (roles?.length) {
    const list = el('dl', 'case-roles');
    for (const role of roles) {
      const item = el('div', role.shared ? 'shared-role' : '');
      item.append(el('dt', '', role.label), el('dd', '', role.description));
      list.append(item);
    }
    content.append(list);
  }
  const image = el('img', 'dialog-image');
  image.src = piece?.image || project.image;
  image.alt = piece?.alt || project.alt || project.title;
  content.append(image);

  const details = [
    ['Objetivo', 'objective'], ['Concepto', 'concept'], ['Aportación individual', 'contribution'],
    ['Herramientas', 'tools'], ['Resultado', 'result'], ['Créditos', 'credit']
  ];
  for (const [title, key] of details) {
    if (piece && key !== 'credit') continue;
    const value = project[key];
    if (!value) continue;
    const detail = el('div', 'dialog-detail');
    detail.append(el('h3', '', title), el('p', '', Array.isArray(value) ? value.join(', ') : value));
    content.append(detail);
  }

  if (project.url) {
    const actions = el('div', 'actions');
    const caseLink = el('a', 'button primary', project.notebook ? 'Ver cuaderno' : 'Ver caso completo');
    caseLink.href = project.url;
    actions.append(caseLink);
    content.append(actions);
  }
  dialog.showModal();
  document.querySelector('.dialog-close').focus();
}
function makeCard(project, piece) {
  const article = el('article', 'project-card');
  const button = el('button');
  button.type = 'button';
  button.setAttribute('aria-label', piece ? `Ampliar ${project.title}: ${piece.title}` : `Ver proyecto ${project.title}`);
  const image = el('img');
  image.src = piece?.preview || project.image;
  image.alt = piece?.alt || project.alt || project.title;
  image.loading = 'lazy';
  image.decoding = 'async';
  const copy = el('div', 'project-copy');
  copy.append(el('p', 'date', piece ? project.title : project.category), el('h3', '', piece?.title || project.title));
  if (!piece) copy.append(el('p', 'muted', project.type || 'Proyecto académico'));
  button.append(image, copy);
  button.addEventListener('click', () => showProject(project, button, piece));
  article.append(button);
  return article;
}

if (projects.length) {
  let view = 'pieces';
  let category = 'Todos';
  const toolbar = el('div', 'gallery-toolbar');
  const viewButtons = el('div', 'filters gallery-views');
  const status = el('p', 'gallery-count');
  viewButtons.setAttribute('role', 'group');
  viewButtons.setAttribute('aria-label', 'Vista de la galería');
  status.setAttribute('role', 'status');
  toolbar.append(viewButtons, status);
  filters.before(toolbar);
  filters.hidden = false;
  filters.setAttribute('role', 'group');
  filters.setAttribute('aria-label', 'Filtrar por disciplina');

  function renderGallery() {
    const visible = projects.filter((project) => category === 'Todos' || project.category === category);
    const groupCount = visible.filter((project) => !project.notebook).length;
    const notebookCount = visible.length - groupCount;
    const names = [groupCount && `${groupCount} ${groupCount === 1 ? 'proyecto' : 'proyectos'}`,
      notebookCount && `${notebookCount} ${notebookCount === 1 ? 'cuaderno' : 'cuadernos'}`].filter(Boolean).join(' y ');
    const showPieces = view === 'pieces';
    grid.classList.toggle('piece-grid', showPieces);
    const entries = showPieces
      ? visible.flatMap((project) => project.pieces.map((piece) => ({ project, piece })))
        .sort((first, second) => (first.piece.galleryOrder ?? 20) - (second.piece.galleryOrder ?? 20))
      : visible.map((project) => ({ project }));
    const cards = entries.map(({ project, piece }) => makeCard(project, piece));
    grid.replaceChildren(...cards);
    status.textContent = showPieces ? `${cards.length} ${cards.length === 1 ? 'pieza' : 'piezas'} · ${names}` : names;
  }

  function addControls(container, choices, initial, select) {
    for (const [value, label] of choices) {
      const button = el('button', '', label);
      button.type = 'button';
      button.setAttribute('aria-controls', grid.id);
      button.setAttribute('aria-pressed', String(value === initial));
      button.addEventListener('click', () => {
        for (const item of container.querySelectorAll('button')) item.setAttribute('aria-pressed', String(item === button));
        select(value);
        renderGallery();
      });
      container.append(button);
    }
  }

  addControls(viewButtons, [['pieces', 'Piezas'], ['cases', 'Proyectos y cuaderno']], view, (value) => { view = value; });
  const categories = ['Todos', ...new Set(projects.map((project) => project.category))];
  addControls(filters, categories.map((name) => [name, name]), category, (value) => { category = value; });
  renderGallery();
}
document.querySelector('.dialog-close').addEventListener('click',()=>dialog.close());dialog.addEventListener('close',()=>lastTrigger?.focus());dialog.addEventListener('click',e=>{if(e.target===dialog){const r=dialog.getBoundingClientRect();if(e.clientX<r.left||e.clientX>r.right||e.clientY<r.top||e.clientY>r.bottom)dialog.close();}});
