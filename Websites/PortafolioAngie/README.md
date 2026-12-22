# Portafolio profesional de Valentina Agredo

## Abrir la vista previa

Abre `index.html` para español o `en/index.html` para inglés. La versión estática usa rutas relativas. El navegador puede abrir las vistas de PDF según su configuración. Para reproducir las condiciones de GitHub Pages, sirve la carpeta con HTTP local.

```powershell
python -m http.server 8000 --bind 127.0.0.1
```

La vista previa se abre en [el servidor local](http://127.0.0.1:8000/index.html). Python se utiliza para preparar y revisar archivos. El sitio publicado funciona con HTML, CSS y JavaScript nativo.

## Estructura

| Ruta | Contenido |
|---|---|
| `index.html`, `en/index.html` | Portadas en español e inglés |
| `proyectos/`, `en/proyectos/` | Veinte proyectos y Sketchbook |
| `assets/css/` | Estilos base, sistema editorial, galería y casos |
| `assets/js/portafolio.js` | Menú móvil, sección activa y filtros |
| `assets/js/visor.js` | Ampliación, navegación y acción para compartir |
| `assets/projects/`, `assets/social/` | Piezas, portadas responsive y vistas previas Open Graph |
| `assets/img/` | Logotipos, iconos, retrato y variantes |
| `assets/docs/` | CV ATS en español |
| `fuentes/` | Plantillas, contenidos y generadores |
| `sitemap.xml` | Rutas canónicas y equivalencias entre idiomas |

## Editar textos, imágenes y proyectos

1. Edita el texto de portada en `fuentes/inicio-es.html` y `fuentes/inicio-en.html`. Los marcadores de bloques conectan la plantilla con la galería, el contacto y el CV.
2. Para cambiar el contenido de un caso, edita `fuentes/proyectos-es.json` y la entrada del mismo identificador en `fuentes/proyectos-en.json`. Mantén las piezas y sus traducciones en el mismo orden. Las entradas usan el orden del archivo español.
   Las notas de diseño que tienen evidencia documental se editan en `fuentes/decisiones.json`. Registra allí ambos idiomas y la fuente de cada nota.
3. Para añadir un proyecto, duplica una entrada como punto de partida y usa un identificador nuevo. Añade su versión inglesa, categoría, tipo, resumen, contexto y crédito documentado. Usa `featured: true` para destacarlo. Deja las fechas, herramientas y resultados sin confirmar fuera de la ficha. Para eliminarlo, retira la entrada en ambos idiomas y elimina sus páginas generadas tras comprobar que ya no reciben enlaces que deban conservarse.
4. Guarda los archivos autorizados en `assets/projects/`. Registra una portada, su variante de 400 px y las dimensiones reales. Cada pieza declara archivo completo, miniatura y texto alternativo en los dos idiomas. Conserva el original y exporta derivados WebP sin cambiar el encuadre de la obra. Guarda una vista social JPEG de 1200 × 630 en `assets/social/` con el mismo identificador.
5. Regenera los HTML y el sitemap. Comprueba los enlaces y abre el caso en las dos versiones después del cambio.

```powershell
python fuentes/generar.py
```

### Actualizar el currículum

Ambos idiomas de la web descargan el mismo CV ATS en español. La vista previa abre ese archivo. Para actualizarlo, sustituye el PDF de `assets/docs/` con el mismo nombre y cambia la fecha de edición en `fuentes/generar.py`. Revisa que el nuevo PDF conserve el texto seleccionable, la foto y los enlaces.

### Contacto y enlaces para LinkedIn

Cada caso ofrece correo con el nombre del proyecto en el asunto, descarga del CV y acceso al perfil. El correo se abre en el programa que utilice el visitante. Los dos idiomas usan el mismo PDF y la dirección de correo se configura junto con el perfil en `fuentes/generar.py`.

El panel «Compartir proyecto» muestra el enlace canónico y una vista previa local con la misma imagen, título y descripción de las etiquetas Open Graph. En la URL pública aparece la opción de compartir en LinkedIn. Después de publicar, comprueba los enlaces en [LinkedIn Post Inspector](https://www.linkedin.com/post-inspector/) para verificar la tarjeta de LinkedIn y actualizar su caché si corresponde.

## Sistema visual

| Decisión | Uso |
|---|---|
| `#000000` y `#FFFFFF` | Contenido principal, contraste y zonas editoriales |
| `#C4A5F5` y `#C4E0FA` | Acentos, fondos suaves y detalles interactivos |
| Tipografía del sistema y Georgia | Lectura, titulares y contraste entre bloques |
| Marca completa, isotipo y favicon aprobados | Cabecera amplia, cabecera móvil y navegador |
| `.shell` y retícula flexible | Márgenes comunes y una, dos o tres columnas |
| Portada con proporción 4:3 | Tarjetas uniformes con la obra contenida |
| Botón principal y enlace secundario | Navegar al caso, descargar, regresar y contactar |
| Estados de foco y movimiento reducido | Recorrido con teclado, enlaces y visor |

Los roles académicos y compartidos se muestran en el bloque de aportación de cada caso. Las láminas de Naturela conservan la distinción entre el trabajo individual y el del equipo.

## Publicar en GitHub Pages

1. Extrae el ZIP. Copia el contenido dentro de `Websites/PortafolioAngie`, en la rama que el repositorio ya use para GitHub Pages. Conserva `.nojekyll` y las carpetas `assets`, `en` y `proyectos` a la misma altura que `index.html`.
2. Revisa los cambios en Git y sube la rama cuando quieras publicar. La configuración actual del repositorio determina el origen de GitHub Pages.
3. Abre ambos idiomas en la URL publicada. Comprueba un caso en cada idioma, el sitemap y la descarga del CV. La URL pública se configura con `BASE` en `fuentes/generar.py`.
4. Para anunciar el sitemap en el dominio, añade `Sitemap: https://scardozoprogramming.github.io/Websites/PortafolioAngie/sitemap.xml` al `robots.txt` de la **raíz** del sitio de GitHub Pages, si corresponde. Un archivo dentro de esta subcarpeta no controla el rastreo del dominio.

## Registro de cambios

- La edición integral sustituye la galería global de piezas por una tarjeta por proyecto. Las 20 obras siguen dentro de sus casos, con su crédito original.
- Se añadió la versión inglesa con los mismos casos, selector de idioma y metadatos de equivalencia.
- Se incorporaron portadas responsive, navegación entre casos, visor con teclado y táctil y vistas previas para compartir.
- Menú, portada y Contacto ofrecen la descarga directa de un único CV ATS en español.
- La galería se amplió con 12 casos de empaque, editorial, publicidad, identidad e ilustración. La procedencia de las nuevas piezas está en `FUENTES_AMPLIACION.md`.
- Los filtros ocupan un único control en móvil. En escritorio se mantienen visibles como botones. «Bocetos y estudios» reúne las exploraciones y Sketchbook.
- Se añadió I Love Pinch a destacados. Ocho casos incorporan un análisis de decisiones respaldado por sus fuentes. La galería usa variantes optimizadas de las obras que ya figuran en las fichas.
- Las fichas de MUSE, Naturela, I Love Pinch, Félix y Trident · Dual Fresh incorporan las aportaciones que Angie confirmó en la revisión.
- El visor ofrece exportaciones de mayor resolución a partir de los PDF originales y permite abrir cada imagen a tamaño completo. Las miniaturas siguen cargándose por separado. La procedencia de las nuevas exportaciones está en `FUENTES_AMPLIACION.md`.
- La edición anterior introdujo el cráneo fragmentado de Sketchbook y el retrato en el CV ATS español.
