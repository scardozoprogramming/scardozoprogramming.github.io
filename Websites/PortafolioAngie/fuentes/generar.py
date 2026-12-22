"""Rebuild the Spanish and English pages using only the Python standard library."""

import json
import posixpath
from html import escape
from pathlib import Path
from urllib.parse import quote, urlsplit


SOURCE = Path(__file__).resolve().parent
SITE = SOURCE.parent
BASE = 'https://scardozoprogramming.github.io/Websites/PortafolioAngie/'
LINKEDIN = 'https://www.linkedin.com/in/angie-valentina-agredo-su%C3%A1rez-060918332/'
EMAIL = 'valentinaagredosuarez@gmail.com'
NAME = 'Angie Valentina Agredo Suárez'
MONTH = {'es': 'Diciembre de 2026', 'en': 'December 2026'}
LOCALE = {'es': 'es-CO', 'en': 'en'}
UI = {
    'es': {
        'profession': 'Diseñadora gráfica junior', 'work': 'Proyectos', 'about': 'Sobre mí', 'education': 'Formación',
        'contact': 'Contacto', 'download': 'Descargar CV', 'home': 'Inicio', 'menu': 'Abrir menú',
        'close_menu': 'Cerrar menú', 'nav': 'Navegación principal', 'skip': 'Saltar al contenido',
        'top': 'Volver arriba ↑', 'credit': 'Diseño y desarrollo por', 'other_language': 'English',
        'heading': 'Proyectos seleccionados', 'gallery_intro': 'Explora por disciplina. Cada caso reúne las piezas de un mismo proyecto.',
        'featured': 'Destacados', 'featured_heading': 'Trabajos destacados', 'all': 'Todos', 'filters': 'Filtrar proyectos',
        'filter_label': 'Filtrar por', 'studies': 'Bocetos y estudios', 'decision_heading': 'Decisiones visibles en las piezas',
        'jump_pieces': 'Ver piezas', 'copy_failed': 'Seleccioné el enlace para que puedas copiarlo.',
        'all_work': 'Ver todos los proyectos', 'case': 'Ver caso', 'notebook': 'Ver cuaderno', 'project': 'proyecto',
        'projects': 'proyectos', 'notebooks': 'y 1 cuaderno', 'notebook_alone': '1 cuaderno', 'item': 'pieza', 'items': 'piezas',
        'case_context': 'Contexto', 'role': 'Aportación y créditos', 'gallery': 'Piezas del proyecto',
        'sketches': 'Piezas del cuaderno', 'back': 'Volver a proyectos', 'share': 'Compartir proyecto',
        'share_link': 'Enlace del proyecto', 'copied': 'Enlace copiado', 'copy': 'Copiar enlace', 'previous': 'Proyecto anterior',
        'share_preview': 'Vista previa del enlace',
        'share_linkedin': 'Compartir en LinkedIn',
        'share_local': 'Esta vista previa es local. Comparte el enlace cuando esta versión esté publicada.',
        'case_contact': 'Contacto y CV', 'case_contact_title': '¿Hablamos de una oportunidad?',
        'case_download': 'Descargar CV ATS', 'case_subject': 'Consulta sobre {project} · Portafolio de Valentina Agredo',
        'next': 'Proyecto siguiente', 'zoom': 'Ampliar', 'close': 'Cerrar visor', 'previous_image': 'Imagen anterior',
        'full_image': 'Abrir imagen completa',
        'next_image': 'Imagen siguiente', 'connect': 'Ver perfil en LinkedIn', 'email': 'Escribir a Valentina',
        'cv': 'Currículum', 'ats': 'CV compatible con ATS · Español',
        'preview': 'Vista previa del PDF', 'download_pdf': 'Descargar PDF', 'new_tab': 'abre en una pestaña nueva',
        'contact_title': '¿Trabajamos en un proyecto?', 'contact_text': 'Busco oportunidades como diseñadora gráfica junior, diseñadora digital, ilustradora o asistente de diseño gráfico. Tengo disponibilidad inmediata y preferencia por el trabajo remoto.',
        'description': 'Portafolio de Valentina Agredo, diseñadora gráfica junior en Cali, Colombia. Selección de proyectos de identidad visual, ilustración, empaques y comunicación visual.',
        'keywords': ['Identidad visual', 'Visual merchandising', 'Packaging', 'Diseño editorial', 'Diseño conceptual', 'Publicidad', 'Ilustración', 'Exploración creativa'],
    },
    'en': {
        'profession': 'Junior graphic designer', 'work': 'Projects', 'about': 'About', 'education': 'Education',
        'contact': 'Contact', 'download': 'Download CV', 'home': 'Home', 'menu': 'Open menu',
        'close_menu': 'Close menu', 'nav': 'Main navigation', 'skip': 'Skip to content',
        'top': 'Back to top ↑', 'credit': 'Design and development by', 'other_language': 'Español',
        'heading': 'Selected projects', 'gallery_intro': 'Explore by discipline. Each case brings the work from one project together.',
        'featured': 'Featured', 'featured_heading': 'Featured work', 'all': 'All', 'filters': 'Filter projects',
        'filter_label': 'Filter by', 'studies': 'Sketches and studies', 'decision_heading': 'Design decisions shown in the work',
        'jump_pieces': 'Explore the work', 'copy_failed': 'The link is selected and ready to copy.',
        'all_work': 'View all projects', 'case': 'View project', 'notebook': 'View sketchbook', 'project': 'project',
        'projects': 'projects', 'notebooks': 'and 1 sketchbook', 'notebook_alone': '1 sketchbook', 'item': 'piece', 'items': 'pieces',
        'case_context': 'Context', 'role': 'Contribution and credits', 'gallery': 'Project work',
        'sketches': 'Sketchbook work', 'back': 'Back to projects', 'share': 'Share project',
        'share_link': 'Project link', 'copied': 'Link copied', 'copy': 'Copy link', 'previous': 'Previous project',
        'share_preview': 'Link preview',
        'share_linkedin': 'Share on LinkedIn',
        'share_local': 'This is a local preview. Share the link once this version is live.',
        'case_contact': 'Contact and CV', 'case_contact_title': 'Let’s talk about an opportunity',
        'case_download': 'Download ATS CV (Spanish)', 'case_subject': 'Enquiry about {project} · Valentina Agredo’s portfolio',
        'next': 'Next project', 'zoom': 'Enlarge', 'close': 'Close viewer', 'previous_image': 'Previous image',
        'full_image': 'Open full-size image',
        'next_image': 'Next image', 'connect': 'View LinkedIn profile', 'email': 'Email Valentina',
        'cv': 'Curriculum vitae', 'ats': 'ATS-friendly CV · Spanish',
        'preview': 'Preview PDF', 'download_pdf': 'Download PDF', 'new_tab': 'opens in a new tab',
        'contact_title': 'Shall we work together?', 'contact_text': 'I’m looking for opportunities as a junior graphic designer, digital designer, illustrator or design assistant. I am available immediately and prefer remote work.',
        'description': 'Portfolio of Valentina Agredo, a junior graphic designer in Cali, Colombia. Selected work in visual identity, illustration, packaging and visual communication.',
        'keywords': ['Visual identity', 'Visual merchandising', 'Packaging', 'Editorial design', 'Conceptual design', 'Advertising', 'Illustration', 'Creative exploration'],
    },
}
CATEGORIES = ['identidad', 'merchandising', 'empaque', 'editorial', 'conceptual', 'publicidad', 'ilustracion', 'exploracion']
PROJECTS = json.loads((SOURCE / 'proyectos-es.json').read_text(encoding='utf-8'))
ENGLISH = json.loads((SOURCE / 'proyectos-en.json').read_text(encoding='utf-8'))
DECISIONS = json.loads((SOURCE / 'decisiones.json').read_text(encoding='utf-8'))
assert {project['slug'] for project in PROJECTS} == ENGLISH.keys()
assert DECISIONS.keys() <= ENGLISH.keys()
for p in PROJECTS:
    p['en'] = ENGLISH[p['slug']]
    assert len(p['pieces']) == len(p['en']['pieces']), p['slug']
    for piece, (title, alt, *label) in zip(p['pieces'], p['en']['pieces']):
        piece['en'] = {'title': title, 'alt': alt, 'label': label[0] if label else ''}


def route(lang, slug=None):
    return ('en/' if lang == 'en' else '') + (f'proyectos/{slug}.html' if slug else 'index.html')


def relative(path, target):
    return posixpath.relpath(target, posixpath.dirname(path) or '.')


def project_name(project, lang):
    return project.get('name_en', project['name']) if lang == 'en' else project['name']


def image_candidates(path, piece):
    largest = {'path': piece['image'], 'width': piece['width']}
    if piece.get('variants'):
        sizes = piece['variants']
    else:
        width = piece.get('preview_width', piece['width'])
        sizes = [{'path': piece['preview'], 'width': width}, largest] if width < piece['width'] else [largest]
    return ', '.join(f'{relative(path, source["path"])} {source["width"]}w' for source in sizes)


def gallery_sizes(piece, featured):
    ratio = min(1, piece['width'] / piece['height'] * .625)
    if featured:
        layout = [(360, 100, 54), (760, 50, 36), (1180, 33.3, 35)]
        desktop = 231
    else:
        layout = [(680, 100, 55), (1000, 50, 43), (1284, 33.3, 35)]
        desktop = 395
    responsive = [f'(max-width: {limit}px) calc({scale * ratio:.1f}vw - {gutter * ratio:.1f}px)'
                  for limit, scale, gutter in layout]
    return ', '.join([*responsive, f'{round(desktop * ratio)}px'])


def cv_link(path):
    return relative(path, 'assets/docs/Angie_Valentina_Agredo_CV_ats_es.pdf')


def download(href, label, klass='', accessible_name=''):
    css = f' class="{klass}"' if klass else ''
    named = f' aria-label="{escape(accessible_name)}"' if accessible_name else ''
    return f'<a{css}{named} href="{href}" download="{posixpath.basename(href)}">{escape(label)}</a>'


def brand(lang, path):
    asset = lambda name: relative(path, 'assets/img/' + name)
    home = relative(path, route(lang)) + '#inicio'
    return (
        f'<a class="wordmark brand-header" href="{home}" aria-label="Valentina Agredo · {UI[lang]["home"]}">'
        f'<picture><source media="(max-width: 760px)" srcset="{asset("isotipo-valentina-96.webp")} 96w, {asset("isotipo-valentina-160.webp")} 160w, {asset("isotipo-valentina.webp")} 320w" sizes="44px" width="320" height="320">'
        f'<img src="{asset("logo-valentina.webp")}" srcset="{asset("logo-valentina-280.webp")} 280w, {asset("logo-valentina-520.webp")} 520w, {asset("logo-valentina.webp")} 1080w" sizes="265px" width="1080" height="297" alt=""></picture>'
        '<span class="brand-mobile-name" aria-hidden="true">Valentina <em>Agredo</em></span></a>'
    )


def page_details(lang, project):
    ui = UI[lang]
    return {
        'title': f'{project_name(project, lang)} | Valentina Agredo' if project else f'Valentina Agredo | {ui["profession"]}',
        'description': project[lang]['summary'] if project else ui['description'],
        'image_path': f'assets/social/{project["slug"] if project else "portafolio"}.jpg',
        'image_alt': project[lang]['cover_alt'] if project else ('Retrato de Valentina Agredo' if lang == 'es' else 'Portrait of Valentina Agredo'),
    }


def frame(lang, body, project=None):
    ui = UI[lang]
    other = 'en' if lang == 'es' else 'es'
    slug = project['slug'] if project else None
    path = route(lang, slug)
    other_url = relative(path, route(other, slug))
    home = relative(path, route(lang))
    asset = lambda name: relative(path, f'assets/{name}')
    details = page_details(lang, project)
    title = details['title']
    description = details['description']
    image = BASE + details['image_path']
    image_alt = details['image_alt']
    url = BASE + path
    org = {
        '@type': 'Person', '@id': BASE + 'index.html#valentina', 'name': NAME,
        'url': BASE + 'index.html', 'sameAs': [LINKEDIN], 'jobTitle': ui['profession'],
        'image': BASE + 'assets/img/valentina-retrato.webp', 'homeLocation': {'@type': 'City', 'name': 'Cali'},
    }
    if project:
        primary = {'@type': 'CreativeWork', 'name': project_name(project, lang), 'url': url, 'description': description,
                   'inLanguage': LOCALE[lang], 'image': image, 'creditText': project[lang]['credit']}
        if project.get('proof') != 'seleccion':
            shared = any(role[0] in ('Crédito compartido', 'Trabajo del equipo') for role in project['es']['roles'])
            primary['contributor' if shared else 'creator'] = {'@id': org['@id']}
    else:
        primary = {'@type': 'WebSite', 'name': 'Valentina Agredo', 'url': url, 'inLanguage': LOCALE[lang],
                   'description': description, 'about': {'@id': org['@id']}}
    data = json.dumps({'@context': 'https://schema.org', '@graph': [org, primary]}, ensure_ascii=False).replace('<', '\\u003c')
    lang_link = f'<a class="language-link" href="{other_url}" hreflang="{LOCALE[other]}" lang="{LOCALE[other]}">{ui["other_language"]}</a>'
    if project:
        navigation = f'<nav class="case-header-nav" aria-label="{ui["nav"]}"><a href="{home}#proyectos">{ui["work"]}</a>{lang_link}</nav>'
        scripts = f'<script defer src="{asset("js/visor.js")}"></script>'
        no_js = ''
    else:
        links = ''.join(f'<a href="#{target}">{ui[name]}</a>' for target, name in [('inicio','home'),('proyectos','work'),('sobre-mi','about'),('formacion','education'),('contacto','contact')])
        cv_label = f'{ui["download"]} · {ui["ats"]}'
        cv_action = download(cv_link(path), ui['download'], accessible_name=cv_label)
        navigation = (f'<button type="button" class="menu-toggle" hidden aria-expanded="false" aria-controls="nav" '
                      f'aria-label="{ui["menu"]}" data-open-label="{ui["menu"]}" data-close-label="{ui["close_menu"]}"><span></span><span></span></button>'
                      f'<nav id="nav" aria-label="{ui["nav"]}">{links}{cv_action}{lang_link}</nav>')
        scripts = f'<script defer src="{asset("js/portafolio.js")}"></script>'
        no_js = '<noscript><style>@media(max-width:760px){.home-page #nav:not(.open){display:flex;position:static;flex-basis:100%;flex-wrap:wrap}}</style></noscript>'
    sheets = ['style.css', 'editorial.css', 'casos.css' if project else 'galeria.css', 'integral.css']
    styles = '\n'.join(f'<link rel="stylesheet" href="{asset("css/" + css)}">' for css in sheets)
    return f'''<!doctype html>
<html lang="{LOCALE[lang]}">
<head>
<meta charset="utf-8">
<meta name="viewport" content="width=device-width, initial-scale=1">
<title>{escape(title)}</title>
<meta name="description" content="{escape(description)}">
<meta name="theme-color" content="#F8F5FC">
<meta name="referrer" content="strict-origin-when-cross-origin">
<link rel="canonical" href="{url}">
<link rel="alternate" hreflang="es-CO" href="{BASE + route("es", slug)}">
<link rel="alternate" hreflang="en" href="{BASE + route("en", slug)}">
<link rel="alternate" hreflang="x-default" href="{BASE + route("es", slug)}">
<meta property="og:type" content="website">
<meta property="og:site_name" content="Valentina Agredo">
<meta property="og:locale" content="{'es_CO' if lang == 'es' else 'en_US'}">
<meta property="og:locale:alternate" content="{'en_US' if lang == 'es' else 'es_CO'}">
<meta property="og:title" content="{escape(title)}">
<meta property="og:description" content="{escape(description)}">
<meta property="og:url" content="{url}">
<meta property="og:image" content="{image}">
<meta property="og:image:type" content="image/jpeg">
<meta property="og:image:width" content="1200">
<meta property="og:image:height" content="630">
<meta property="og:image:alt" content="{escape(image_alt)}">
<meta name="twitter:card" content="summary_large_image">
<meta name="twitter:title" content="{escape(title)}">
<meta name="twitter:description" content="{escape(description)}">
<meta name="twitter:image" content="{image}">
<meta name="twitter:image:alt" content="{escape(image_alt)}">
<link rel="icon" href="{asset("img/favicon.ico")}">
<link rel="apple-touch-icon" sizes="180x180" href="{asset("img/favicon-180.png")}">
{styles}
{no_js}
<script type="application/ld+json">{data}</script>
{scripts}
</head>
<body class="{'case-page' if project else 'home-page'}">
<a class="skip" href="#contenido">{ui["skip"]}</a>
<header class="header"><div class="shell nav-wrap">{brand(lang,path)}{navigation}</div></header>
{body}
<footer class="footer"><div class="shell footer-inner">
  <a class="wordmark brand-footer" href="{home}#inicio" aria-label="Valentina Agredo · {ui["home"]}"><img src="{asset("img/isotipo-valentina.webp")}" srcset="{asset("img/isotipo-valentina-96.webp")} 96w, {asset("img/isotipo-valentina-160.webp")} 160w, {asset("img/isotipo-valentina.webp")} 320w" sizes="72px" width="320" height="320" alt="" loading="lazy"></a>
  <div class="footer-copy"><p>© 2026 Valentina Agredo.</p><p>{ui["credit"]} <a href="https://scardozoprogramming.github.io/" target="_blank" rel="noopener noreferrer">Santiago Cardozo Botero</a></p></div>
  <div class="footer-actions"><a href="{home}#contacto">{ui["contact"]}</a><a href="#contenido">{ui["top"]}</a></div>
</div></footer>
</body>
</html>
'''


def showcase(lang, path):
    ui = UI[lang]

    def card(project, featured=False, priority=False):
        copy = project[lang]
        slug = project['slug']
        href = relative(path, route(lang, slug))
        piece = project['pieces'][0]
        cover = relative(path, piece['preview'])
        title = escape(project_name(project, lang))
        kind = escape(copy['type'])
        if project.get('year'):
            kind += f' · {project["year"]}'
        candidates = image_candidates(path, piece)
        sizes = gallery_sizes(piece, featured)
        loading = 'fetchpriority="high"' if priority else 'loading="lazy"'
        image = f'<img src="{cover}" srcset="{candidates}" sizes="{sizes}" width="{piece["width"]}" height="{piece["height"]}" alt="{escape(piece[lang]["alt"])}" {loading} decoding="async">'
        if featured:
            return f'<article><a class="featured-card" href="{href}"><div class="featured-media">{image}</div><div class="featured-card-copy"><p>{escape(copy["discipline"])}</p><h3>{title}</h3><p>{escape(copy["summary"])}</p></div></a></article>'
        count = len(project['pieces'])
        tag = ui['item'] if count == 1 else ui['items']
        study = project.get('proof') == 'seleccion' or project['notebook']
        return f'''<article class="project-card" data-category="{project["category"]}" data-featured="{str(project["featured"]).lower()}" data-study="{str(study).lower()}" data-notebook="{str(project["notebook"]).lower()}">
  <a class="project-link" href="{href}">
    <div class="project-image">{image}</div>
    <div class="project-copy"><p class="date">{escape(copy["discipline"])}</p><h3>{title}</h3>
      <p class="project-type">{kind} · {count} {tag}</p><p class="project-summary">{escape(copy["summary"])}</p>
      <span class="project-action">{ui["notebook"] if project["notebook"] else ui["case"]} <span aria-hidden="true">↗</span></span></div>
  </a>
</article>'''

    features = '\n'.join(card(project, True, priority=i < 2)
                         for i, project in enumerate(p for p in PROJECTS if p['featured']))
    cards = '\n'.join(card(project) for project in PROJECTS)
    names = [(code, label) for code, label in zip(CATEGORIES, ui['keywords'])
             if code != 'exploracion' and any(p['category'] == code for p in PROJECTS)]
    filters_data = [('all', ui['all']), ('featured', ui['featured']), *names, ('exploracion', ui['studies'])]
    filters = ''.join(f'<button type="button" data-filter="{code}" aria-pressed="{str(code == "all").lower()}" aria-controls="project-grid">{escape(name)}</button>'
                      for code, name in filters_data)
    options = ''.join(f'<option value="{code}">{escape(name)}</option>' for code, name in filters_data)
    total = sum(not p['notebook'] for p in PROJECTS)
    notebooks = sum(p['notebook'] for p in PROJECTS)
    assert notebooks == 1
    featured_block = f'''<section id="destacados" class="featured" aria-labelledby="featured-heading"><div class="shell featured-content">
  <div class="featured-heading"><h2 id="featured-heading">{ui["featured_heading"]}</h2><a class="featured-more" href="#proyectos">{ui["all_work"]}</a></div>
  <div class="featured-grid">{features}</div></div></section>'''
    gallery = f'''<section id="proyectos" class="section shell" aria-labelledby="projects-heading">
  <div class="section-heading"><h2 id="projects-heading">{ui["heading"]}</h2><p>{ui["gallery_intro"]}</p></div>
  <div class="project-controls">
    <div id="project-filters" class="filters" role="group" aria-label="{ui["filters"]}" hidden>{filters}</div>
    <div class="compact-filters" hidden><label for="project-discipline">{ui["filter_label"]}</label>
      <select id="project-discipline" aria-controls="project-grid">{options}</select>
    </div>
    <p id="project-count" class="gallery-count" role="status" data-one="{ui["project"]}" data-many="{ui["projects"]}" data-notebooks="{ui["notebooks"]}" data-notebook-alone="{ui["notebook_alone"]}">{total} {ui["projects"]} {ui["notebooks"]}</p>
  </div>
  <div id="project-grid" class="project-grid grouped-grid">{cards}</div>
</section>'''
    return featured_block, gallery


def contact(lang, path):
    ui = UI[lang]
    href = cv_link(path)
    name = ui['ats']
    option = f'''<div class="cv-option">
  <h4>{escape(name)}</h4><p>{MONTH[lang]}</p><div>
  {download(href, ui["download_pdf"], "button secondary", f'{ui["download_pdf"]} · {name}')}
  <a class="text-link" href="{href}" target="_blank" rel="noopener" aria-label="{ui["preview"]} · {escape(name)} ({ui["new_tab"]})">{ui["preview"]}</a>
</div></div>'''
    return f'''<section id="contacto" class="contact" aria-labelledby="contact-title">
  <div class="shell contact-grid"><div><h2 id="contact-title">{ui["contact_title"]}</h2>
    <p>{ui["contact_text"]}</p><div class="actions">
    <a class="button primary" href="mailto:{EMAIL}">{ui["email"]}</a>
    <a class="button secondary" href="{LINKEDIN}" target="_blank" rel="noopener noreferrer" aria-label="{ui["connect"]} ({ui["new_tab"]})">{ui["connect"]}</a></div>
  </div><section class="cv-panel" aria-labelledby="cv-title"><h3 id="cv-title">{ui["cv"]}</h3>{option}</section></div>
</section>'''


def homepage(lang):
    path = route(lang)
    body = (SOURCE / f'inicio-{lang}.html').read_text(encoding='utf-8')
    body = body.replace('src="assets/', f'src="{relative(path, "assets")}/')
    portrait_sizes = [(240, '-240'), (360, '-360'), (480, '-480'), (1000, '')]
    choices = ', '.join(f'{relative(path, f"assets/img/valentina-retrato{suffix}.webp")} {width}w'
                        for width, suffix in portrait_sizes)
    body = body.replace('{{retrato_responsive}}', f'srcset="{choices}" sizes="(max-width: 740px) 25vw, (max-width: 1100px) 32vw, 345px"')
    featured, gallery = showcase(lang, path)
    body = body.replace('{{destacados}}', featured).replace('{{proyectos}}', gallery)
    body = body.replace('{{contacto}}', contact(lang, path))
    ui = UI[lang]
    body = body.replace('{{descarga}}', download(cv_link(path), ui['download'], 'button secondary', f'{ui["download"]} · {ui["ats"]}'))
    return frame(lang, f'<main id="contenido" tabindex="-1">\n{body}</main>')


def case_contact(lang, path, title):
    ui = UI[lang]
    subject = quote(ui['case_subject'].format(project=title), safe='')
    return f'''<section id="contacto-del-proyecto" class="case-contact" aria-labelledby="case-contact-title" tabindex="-1">
    <h2 id="case-contact-title">{ui["case_contact_title"]}</h2>
    <div class="case-contact-actions">
      <a class="button primary" href="mailto:{EMAIL}?subject={subject}">{ui["email"]}</a>
      {download(cv_link(path), ui["case_download"], "button secondary")}
      <a class="text-link" href="{LINKEDIN}" target="_blank" rel="noopener noreferrer" aria-label="{ui["connect"]} ({ui["new_tab"]})">{ui["connect"]}</a>
    </div>
  </section>'''


def share_project(lang, path, details):
    ui = UI[lang]
    url = BASE + path
    image = relative(path, details['image_path'])
    share_url = 'https://www.linkedin.com/sharing/share-offsite/?url=' + quote(url, safe='')
    return f'''<details class="share"><summary>{ui["share"]}</summary>
    <div class="share-content">
      <figure class="share-preview">
        <figcaption>{ui["share_preview"]}</figcaption>
        <img src="{image}" width="1200" height="630" alt="{escape(details["image_alt"])}" loading="lazy" decoding="async">
        <div class="share-preview-copy">
          <strong>{escape(details["title"])}</strong>
          <p>{escape(details["description"])}</p>
          <small>{urlsplit(BASE).netloc}</small>
        </div>
      </figure>
      <div class="share-fields">
        <label for="project-url">{ui["share_link"]}</label>
        <input id="project-url" type="url" readonly value="{url}">
        <div class="share-actions">
          <button id="copy-project" type="button" class="button secondary" hidden data-copied="{ui["copied"]}" data-copy-failed="{ui["copy_failed"]}">{ui["copy"]}</button>
          <a id="share-linkedin" class="text-link" href="{share_url}" target="_blank" rel="noopener noreferrer" hidden aria-label="{ui["share_linkedin"]} ({ui["new_tab"]})">{ui["share_linkedin"]}</a>
        </div>
        <p id="share-local-note" hidden>{ui["share_local"]}</p>
        <span id="copy-feedback" role="status"></span>
      </div>
    </div>
  </details>'''


def case(lang, project, before, after):
    ui = UI[lang]
    copy = project[lang]
    slug = project['slug']
    path = route(lang, slug)
    home = relative(path, route(lang))
    roles = ''.join(f'<div{" class=shared-role" if label in ("Crédito compartido","Trabajo del equipo","Shared credit","Team contribution") else ""}><dt>{escape(label)}</dt><dd>{escape(detail)}</dd></div>' for label, detail in copy['roles'])
    hero = relative(path, project['cover'])
    hero_small = relative(path, project['small_cover'])
    work = []
    for piece in project['pieces']:
        caption = piece[lang]
        small = relative(path, piece['preview'])
        large = relative(path, piece.get('detail', piece['image']))
        width, height = piece['width'], piece['height']
        label = f'<span class="case-role-label">{escape(caption["label"])}</span>' if caption['label'] else ''
        responsive = f' srcset="{image_candidates(path, piece)}" sizes="(max-width: 680px) calc(100vw - 56px), 42vw"'
        work.append(f'''<figure class="case-piece project-card">
  <a class="image-trigger" href="{large}" aria-label="{ui["zoom"]} · {escape(caption["title"])}">
    <img src="{small}" width="{width}" height="{height}"{responsive} alt="{escape(caption["alt"])}" loading="lazy" decoding="async">
  </a>
  <figcaption class="project-copy"><span class="case-caption">{escape(caption["title"])}</span>{label}</figcaption>
</figure>''')
    adjacent = []
    for item, label in [(before,'previous'),(after,'next')]:
        if item:
            adjacent.append(f'<a href="{relative(path,route(lang,item["slug"]))}" rel="{"prev" if label == "previous" else "next"}"><span>{ui[label]}</span><strong>{escape(project_name(item, lang))}</strong></a>')
    name = project_name(project, lang)
    title = escape(name)
    project_type = escape(copy['type'])
    if project.get('year'):
        project_type += f' · {project["year"]}'
    notes = ''
    if slug in DECISIONS:
        items = ''.join(f'<div><dt>{escape(label)}</dt><dd>{escape(detail)}</dd></div>'
                        for label, detail in DECISIONS[slug][lang])
        notes = f'''<section class="case-decisions" aria-labelledby="decisions-heading">
    <h2 id="decisions-heading">{ui["decision_heading"]}</h2><dl>{items}</dl>
  </section>'''
    body = f'''<main id="contenido" class="section shell case-sheet" tabindex="-1">
  <a class="case-back" href="{home}#proyectos">← {ui["back"]}</a>
  <header class="case-intro case-lead"><div>
    <p class="kicker">{escape(copy["discipline"])}</p><h1>{title}</h1>
    <p class="date">{project_type}</p><p class="lead">{escape(copy["summary"])}</p>
    <div class="case-shortcuts">
      <a class="case-jump" href="#piezas">{ui["jump_pieces"]} <span aria-hidden="true">↓</span></a>
      <a class="case-jump" href="#contacto-del-proyecto">{ui["case_contact"]}</a>
    </div>
  </div><figure class="case-cover"><img src="{hero}" srcset="{hero_small} 400w, {hero} {project["width"]}w" sizes="(max-width: 760px) 90vw, 48vw" width="{project["width"]}" height="{project["height"]}" alt="{escape(copy["cover_alt"])}" fetchpriority="high" decoding="async"></figure></header>
  <div class="case-context">
    <section aria-labelledby="context-heading"><h2 id="context-heading">{ui["case_context"]}</h2><p>{escape(copy["context"])}</p></section>
    <section aria-labelledby="role-heading"><h2 id="role-heading">{ui["role"]}</h2><dl class="case-roles">{roles}</dl><p class="case-credit">{escape(copy["credit"])}</p></section>
  </div>
  {notes}
  <section aria-labelledby="piezas"><h2 id="piezas">{ui["sketches"] if project["notebook"] else ui["gallery"]}</h2>
    <div class="project-grid case-gallery">{''.join(work)}</div>
  </section>
  {case_contact(lang, path, name)}
  {share_project(lang, path, page_details(lang, project))}
  <nav class="case-neighbors" aria-label="{ui["work"]}">{''.join(adjacent)}</nav>
</main>
<dialog id="image-viewer" class="image-viewer" aria-labelledby="viewer-label">
  <header><p id="viewer-label"></p><button data-close type="button" aria-label="{ui["close"]}">×</button></header>
  <img alt="">
  <div class="viewer-controls"><button data-prev type="button" aria-label="{ui["previous_image"]}">←</button>
  <p id="viewer-position" role="status"></p><button data-next type="button" aria-label="{ui["next_image"]}">→</button></div>
  <a class="viewer-full-image" data-full-image href="#piezas" target="_blank" rel="noopener noreferrer"
    aria-label="{ui["full_image"]} ({ui["new_tab"]})">{ui["full_image"]}<span aria-hidden="true"> ↗</span></a>
</dialog>'''
    return frame(lang, body, project)


def write(path, content):
    dest = SITE / path
    dest.parent.mkdir(parents=True, exist_ok=True)
    dest.write_text(content, encoding='utf-8')


if __name__ == '__main__':
    for lang in LOCALE:
        write(route(lang), homepage(lang))
        for i, project in enumerate(PROJECTS):
            neighbors = (PROJECTS[i-1] if i else None, PROJECTS[i+1] if i+1 < len(PROJECTS) else None)
            write(route(lang, project['slug']), case(lang, project, *neighbors))

    sitemap = ['<?xml version="1.0" encoding="UTF-8"?>',
               '<urlset xmlns="http://www.sitemaps.org/schemas/sitemap/0.9" xmlns:xhtml="http://www.w3.org/1999/xhtml">']
    for slug in [None, *(project['slug'] for project in PROJECTS)]:
        alternates = ''.join(f'<xhtml:link rel="alternate" hreflang="{locale}" href="{BASE + route(lang, slug)}" />' for lang, locale in LOCALE.items())
        for lang in LOCALE:
            sitemap.append(f'  <url><loc>{BASE + route(lang, slug)}</loc>{alternates}</url>')
    write('sitemap.xml', '\n'.join([*sitemap, '</urlset>']) + '\n')
