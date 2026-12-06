# Valentina Agredo · Portafolio V1.6

Versión base, en español, sin dependencias ni instalación. Abrir `index.html` para probarla o publicar la carpeta completa en un alojamiento estático (por ejemplo GitHub Pages). No se ha publicado nada.

## Estructura
- `index.html`: contenido y navegación.
- `assets/css/style.css`: estilos y responsive.
- `assets/js/projects.js`: datos de proyectos, inicialmente vacío.
- `assets/js/main.js`: navegación, filtros y visor accesible de proyectos.
- `assets/img/`: retrato, logo aprobado, isotipo y favicon.
- `assets/projects/`: reservar para evidencias de proyectos autorizadas.

## Pendientes
- Los recursos abstractos de composición son decorativos, no proyectos de Valentina.
- Trabajos reales. No se muestran tarjetas ficticias. La galería se activa al cargar datos.
- Hoja de vida pública actualizada y aprobada; no se adjunta la antigua ni se publica el teléfono o correo sin confirmar su difusión en la web. El contacto utiliza LinkedIn.
- Confirmar fecha de titulación y comprobar el enlace del perfil si se personaliza su URL. No incluir el diplomado como iniciado hasta febrero de 2027.
- Los niveles de software son autoevaluaciones. No se afirma experiencia laboral.

## Incorporación de proyectos
Copiar las imágenes optimizadas en `assets/projects/`. En `projects.js`, agregar objetos con `title`, `category`, `image` (ruta relativa) y `alt`, y opcionalmente `date`, `type`, `objective`, `concept`, `contribution`, `tools` (array), `result`. Esquema, no contenido ficticio: `{ title: ..., category: ..., image: ..., alt: ..., date: ..., type: ..., objective: ..., concept: ..., contribution: ..., tools: [...], result: ... }`. La galería crea filtros y fichas automáticamente. Usar material propio o autorizado y especificar la aportación personal en trabajos grupales.

Paleta: #000000, #FFFFFF, #C4A5F5, #C4E0FA. Tonos derivados se utilizan para mejorar legibilidad y contraste. Tipografía del sistema y Georgia, sin fuentes externas. El enlace a LinkedIn se conserva según el usuario; el acceso público no pudo verificarse externamente.

## V1.3
- Retrato profesional optimizado en WebP con transparencia, ahora en portada; se mantiene la fotografía generada de V1.2.
- Composición editorial, motivos vectoriales decorativos, archivo creativo sin proyectos ficticios, tarjetas de áreas y favicon tipográfico provisional.
- Se conserva el crédito de desarrollo y la galería basada en `assets/js/projects.js`. En esa versión todavía quedaban pendientes el logotipo, los proyectos y la hoja de vida actualizada.

### V1.4
- Corrección de la estructura del apartado Sobre mí: todos sus bloques dentro del contenedor común.
- Márgenes laterales adaptativos y crédito junto al copyright cuando el ancho lo permite.

### V1.5
- Eliminado Premiere Pro de las herramientas: no lo ha utilizado, según la corrección del usuario.

### V1.6
- Logo completo aprobado en cabecera, isotipo circular en footer, favicon cuadrado en PNG e ICO y acceso directo iOS. Los recursos WebP conservan transparencia.
- Se preservan márgenes, retrato, crédito y contenidos de V1.5.
