# Arquitectura y algoritmo

## Separación de responsabilidades
- `core.js`: módulo puro, exportable como CommonJS para Node y como `window.FixedRotation` en la web. Sin DOM ni almacenamiento. Funciones de sorteo, planificación, validación de rondas, resultados, ranking, historial, copia y restauración.
- `app.js`: controlador de interfaz por eventos, HTML construido con escaping de entradas, estado y persistencia. No realiza peticiones de red. La vista se reconstruye al cambiar el estado, no cada segundo; el reloj se actualiza sin reconstruir el DOM.
- `rotation.css`: estilos encapsulados, identidad existente, roles con color y etiquetas, distribución de pistas, modo nocturno, proyección e impresión.
- `xlsx-export.js`: reutiliza empaquetado ZIP / Open XML. Se expone `buildSheets(sheets)` sin alterar la interfaz del exportador Open Play. Se corrige el orden de autoFilter y mergeCells en ambos modos.
- Los módulos anteriores retienen sus claves de almacenamiento. Rotación fija utiliza claves propias versionadas `volleyplaya.fixed-rotation.v1` y `volleyplaya.fixed-rotation.history.v1`. Existe validación al importar JSON; datos dañados en almacenamiento se conservan en una clave de recuperación antes de crear una sesión limpia.

## Modelo de datos
| Entidad | Campos |
|---|---|
| Tournament | id, version, name, start, duration, transition, roundCount, scoring, target, winByTwo, tie, fixedGroup, phase, step, players, courts, draw, rounds, events, startedAt, finishedAt |
| Player | id numérico único local, name, nickname, gender f/m/?, level 0–5, status, arrival, group A/B, locked |
| Court | id único, name, active |
| Draw | seed, time, A/B ordenados, courts ordenadas, inputs y orden original, confirmed, confirmedAt, grupos confirmados, reglas y excepciones |
| Round | number, status, eligible, matches, rest, fixedGroup, mode, repeats, start/end, deadline/remaining |
| Match | id, court, a/b parejas, fixed (roles congelados), status, result, start/end |
| Result | sets, pfA, pfB, winner a/b/draw |
| Historias | Derivadas de rondas y resultados (no se duplican contadores que podrían descuadrarse); mapas de compañeros/rivales, registros por pista y compatibilidad |

## Sorteo
El motor obtiene una semilla de 32 bits con Web Crypto cuando está disponible. Con esa semilla genera una secuencia determinista y una permutación Fisher–Yates usando rechazo para evitar sesgo por módulo. Ordena el padrón no bloqueado por ID, coloca en A las mujeres y hombres bloqueados allí, completa A con los hombres sorteados y deja el resto en B. No interpreta nombres como género. Las excepciones (impar, género sin confirmar o reglas incompatibles) necesitan autorización explícita. Si hay nivel opcional, intercala niveles altos y bajos en el orden inicial para distribuirlos; no es una predicción de rendimiento. La semilla, roster, bloqueos y orden se conservan. Una modificación posterior manual se distingue del sorteo.

## Rotación estricta con capacidad total
Sea k el número de pistas activas necesarias, con 2k integrantes en cada grupo.
- Dos fijos permanecen en la pista j durante toda la secuencia regular.
- En la ronda r con índice desde 0, los rotativos de la pista j provienen de la posición lógica `(j − (r mod k) + k) mod k`.
- En la primera vuelta se usan puestos 0 y 1, y en la segunda se invierten mediante XOR con `floor(r/k) mod 2`.
- Para cada rotativo recorre k pistas y después los otros k fijos. Por tanto, en 2k rondas se empareja una vez con los 2k fijos, sin descansos ni duplicaciones.
- Tras dos vueltas, en una configuración sin cambios, vuelven a aparecer parejas por necesidad matemática. Se informa el número previsto de repeticiones.

## Capacidad reducida o incidencias
- Capacidad de cada ronda: mínimo entre pistas activas, floor(fijos disponibles/2), floor(rotativos disponibles/2).
- Las parejas de fijos forman posiciones lógicas; se mantiene la pista preferida mientras es viable. Cuando faltan pistas, hay asistencia desigual o un grupo impar, se ajustan posiciones, descansos y parejas de fijos; no se garantiza la permanencia física estricta.
- Se priorizan descansos previos y consecutivos para escoger pares fijos activos.
- La asignación de rotativos a puestos activos y puestos ficticios de descanso usa el algoritmo húngaro (coste mínimo). Las repeticiones de pareja tienen un peso dominante, seguidas del uso previo, descanso y rival fijo. Se favorece el destino de rotación regular cuando hay empate. Una búsqueda local determinista intercambia rotativos entre pistas si mejora variedad de rivales sin aumentar el número de parejas repetidas ni cambiar quién descansa.
- La selección de posiciones fijas y el calendario futuro son heurísticos; el óptimo global multirronda no se puede certificar para todos los casos. En configuraciones con pocas plazas, es imposible evitar todos los descansos consecutivos. Las estadísticas previstas muestran desigualdades y repeticiones.
- Se conserva el prefijo de rondas iniciadas/finalizadas, incluso si un jugador se retira o una pista se cierra. La planificación posterior incorpora esas asignaciones y resultados para calcular uso previo. Los rivales fijos de una pista se repiten necesariamente; rotativos que viajan juntos pueden volver a enfrentarse.

## Puntuación y compatibilidad
Por tiempo acepta empate. Puntos 15, 21 o personalizados y mejor de 3 sets (21/21/15) permiten configurar margen mínimo de dos por defecto o de uno. Se valida final de partido. Cada integrante recibe PF/PC de su pareja; gana/pierde según el partido o los sets ganados. Gana quien cumple el objetivo y la diferencia. Los cuatro criterios de desempate configurables presentan el orden completo; por defecto porcentaje de victorias, diferencia media, victorias, puntos; sin partidos no se asigna posición. Los empates exactos comparten posición.

La fórmula de compatibilidad observada se ha conservado de Open Play:
```
I = clamp(5, 95, round(50 + n/(n+4) *
    ((victorias/n - expectativaElo/n)*95 + (PF-PC)/n*1.4)))
```
Se usa expectativa Elo de la pareja antes del partido, actualización de rating K=24 y nivel inicial 1000 + (nivel−3)·26. No se generan valores para parejas que no han disputado un partido. La confianza es baja con 1–2 encuentros, media con 3–5 y alta a partir de 6, igual que la herramienta anterior. La etiqueta de confianza es orientativa; no equivale a significación estadística. Los índices representan rendimiento observado dentro de la jornada, no una probabilidad de ganar ni una comparación fiable general de jugadores.

## Escalabilidad y límites
- Para capacidad completa, por ronda se obtiene una permutación directa O(n); reconstruir todo el historial antes de cada ronda añade coste aproximadamente cuadrático en número de rondas.
- Para capacidad parcial, la asignación húngara es O(b³) en el número de rotativos, y la mejora local O(b²) por pasada. Las matrices estadísticas de UI limitan por ahora sus primeros 100 participantes; el Excel exporta todas las relaciones. Los límites de seguridad/formatos de entrada son muy superiores a 24 personas y seis pistas.
- Pruebas ejecutadas con 200 y 300 participantes; para calendarios de cientos de rondas conviene cache incremental de historiales, Web Worker para generar, paginación/virtualización de tablas y exportación matricial dispersa si se manejan miles de jugadores.
- Para múltiples organizadores simultáneos, sincronización entre dispositivos, historial ilimitado o recuperación de dispositivos, sería necesario un backend (p. ej. persistencia y control de revisiones) autorizado por el usuario. En esta versión GitHub Pages es hosting estático; solo se sincronizan pestañas del mismo navegador por evento storage y no se resuelven ediciones concurrentes conflictivas.
