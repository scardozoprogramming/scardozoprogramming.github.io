# VolleyPlaya — Volley Beach Santi
**Actualización 2026.12.26-rf.1** · Modalidad Americano mixto — Rotación fija v1.0.0.

Esta entrega parte de la carpeta pública real `Websites/VolleyPlaya` de `scardozoprogramming/scardozoprogramming.github.io`, rama `main`, verificada por SHA de todos los archivos descargados. Árbol de origen de `site`: `fa09a8dec34aedbe36dad8ea2997c2b6c99ab685`; árbol de `tests`: `58ce708dd9fe225a30530f15fd9a4381d46b4c2c`. No se ha escrito en GitHub.

## Instalación / actualización (Windows)
1. Haz copia de la carpeta actual y, desde el navegador que utilizas para organizar, exporta copias JSON de las jornadas importantes.
2. Descomprime el ZIP en una carpeta temporal. En su interior encontrarás `VolleyPlaya/`.
3. Copia **el contenido de esa carpeta** (no la carpeta duplicada dentro de ella) a:
   `C:\Users\santi\Documents\GitHub\scardozoprogramming.github.io\Websites\VolleyPlaya\`
   Acepta reemplazar archivos coincidentes. No borres otros proyectos ni carpetas del repositorio.
4. Para probar en local, abre terminal en `VolleyPlaya` y ejecuta:
   ```powershell
   py -m http.server 8765 --directory site
   ```
   Abre http://localhost:8765/index.html. Nueva modalidad: http://localhost:8765/americano/rotacion/index.html.
5. En GitHub Pages la ruta, una vez que tú publiques, será:
   `https://scardozoprogramming.github.io/Websites/VolleyPlaya/site/americano/rotacion/index.html`.
   No hay proceso de compilación, cuenta, CDN ni servicio de pago. La web actual seguirá funcionando desde `site/index.html`. La actualización de GitHub queda bajo tu control.

**Importante:** localStorage depende del origen (dominio/puerto). Las partidas del sitio publicado no aparecen automáticamente en localhost y viceversa. Utiliza exportación/importación JSON.

## Estructura
Se conserva la arquitectura HTML/CSS/JS de la aplicación existente; no se introduce React, Vite, Tailwind ni backend porque obligaría a reconstruir módulos ya funcionales. Las pruebas existentes y el archivo legado `volleyplaya.html` se conservan.

```
VolleyPlaya/
  VERSION
  README.md
  volleyplaya.html                   # legado original, sin alterar
  site/
    index.html                       # aprendizaje, navegación de competiciones
    torneo.html                      # parejas fijas y marcador
    cambio-parejas.html              # catálogo; acceso a rotación fija
    liga.html                        # liga
    styles.css, beach-theme.css, experience.css, theme.css
    app.js, tournament-formats.js, league*.js, court-motion.js
    i18n*.js, theme.js, assets/
    americano/
      index.html, jugar.html        # guía y Open Play existentes
      assets/                       # motor y estilos existentes, XLSX compartido
      rotacion/                     # NUEVO módulo independiente integrado
        index.html                  # pantalla, guía, enlaces
        rotation.css                # interfaz responsive, proyección, impresión
        core.js                     # motor puro, modelos, validación, estadísticas
        app.js                      # estado, asistente, UI, acciones y exportaciones
  tests/                            # suite original + pruebas nuevas
  docs/
    CAMBIOS.md
    VALIDACION.md
    ARQUITECTURA.md
```

## Manual de uso
- Inicio → «Americano mixto — Rotación fija» (o Torneos → Cambio de parejas).
- Configura nombre, inicio previsto, duración, transición, rondas, puntuación y orden de desempate. El reloj comienza al iniciar la ronda real, no al planificarla.
- Añade participantes (IDs únicos) o importa TXT/CSV: una línea por persona en el orden `nombre;f/m/?;nivel;A/B`. Género, nivel y grupo pueden quedar pendientes durante la preparación. El nivel es opcional; «Sin nivel» se considera neutro para la estimación. Una reserva no entra al sorteo.
- Configura pistas y nombres; activa/desactiva cualquiera. Para añadir grandes cantidades, usa la cantidad en el formulario de pistas.
- Realiza un sorteo con semilla aleatoria o introduce una semilla conocida. Puedes bloquear grupos en Participantes o asignarlos manualmente. El resultado incluye el orden de pistas, grupos y semilla. Revisa y confirma.
- Para reproducir la prueba real: «Cargar caso de prueba de 24», confirma el género de Lix antes de sortear (o autoriza una excepción). Regi tiene hora prevista 10:30 como dato informativo; marca «Ausencia temporal» si todavía no llegó. Los dos Alex tienen identificadores distintos. Los hombres provisionales en A vienen bloqueados en la muestra; puedes desbloquearlos.
- Previsualiza rondas, cantidades de partidos y descansos. Cambiar manualmente una asignación rompe la rotación estricta de esa ronda de forma explícita; se vuelve a calcular solo el calendario posterior. Confirma la competición e inicia la ronda 1.
- Registra el resultado en cada pista. El organizador puede pausar/reanudar, cerrar una ronda, omitir resultados de forma expresa y comenzar antes del fin de la transición con confirmación. Se registran fechas reales. «Vista de proyección» presenta las pistas y el reloj con un encabezado reducido.
- Para llegadas tardías, ausencia, lesión, retirada o nueva pista, usa Participantes y pistas. El cambio actualiza automáticamente las rondas pendientes y nunca sobreescribe una ronda iniciada o finalizada; revisa las advertencias. Si no queda capacidad suficiente, el historial permanece intacto y se eliminan las pendientes no válidas; puedes volver a generar al recuperar capacidad.
- Al finalizar, consulta clasificación general, grupos y género, historial, pistas, compañeros/rivales y compatibilidad. Si todos los disponibles han disputado su primer partido, aparece un aviso.
- Excel y datos: descarga XLSX de 16 hojas; CSV de informe con secciones separadas por filas vacías; JSON con toda la sesión; texto para WhatsApp. «Imprimir / Guardar PDF» genera el informe para el diálogo de impresión del navegador (elige Guardar como PDF).
- Puedes cerrar y reabrir el navegador; se restaura la sesión. Al crear un torneo nuevo, finalizarlo o importar otro, se guarda una copia en el historial. No se envían nombres ni resultados a servicios remotos.

## Pruebas
```powershell
node --test tests/*.test.cjs
```
Node ejecuta las pruebas del motor, los formatos originales, idioma, tema, animaciones, exportador y modelo de liga.

Pruebas de navegador (opcionales, no son dependencias de ejecución de la web):
```powershell
py -m pip install playwright
py -m playwright install chromium
# Con el servidor local de arriba en otra terminal:
py tests/browser-fixed-rotation.py
py tests/browser-site-smoke.py
```
Si ya tienes Chromium/Chrome compatible, configura `CHROME_BIN` con su ruta. Los scripts guardan capturas y exportaciones en `artifacts/` (no se necesita publicarla en GitHub).
Consulta `docs/VALIDACION.md` para evidencias, límites y comprobaciones pendientes.
