# Validación de la entrega · 2026.12.26-rf.1

## Base de referencia
Se descargó la estructura real del repositorio público, comprobando cada blob contra el SHA de los árboles GitHub. Total de pruebas preexistentes: **70**, de las cuales 69 pasaban y 1 fallaba: `motion.test.cjs` esperaba ocho modos cuando el proyecto ya tenía diez. Se corrigió el contador y se ejecutaron las pruebas de anclaje de los diez recorridos. No se suprimió ninguna prueba ni se modificó el motor de entrenamiento.

## Resultados de pruebas ejecutadas
| Verificación | Resultado |
|---|---|
| Node 24, `node --test tests/*.test.cjs` | **92/92 pasadas**: 70 originales (una actualización de expectativa) + 22 nuevas |
| Caso 24 · 6 pistas · 12 rondas | 72 partidos, 144 parejas distintas, cada jugador 12 partidos y 12 compañeros, cero descansos |
| Rotación | Avance de una pista, retorno a la primera y cambio de lado al finalizar la vuelta: comprobados |
| Restricciones | Sin duplicaciones simultáneas, parejas A+B, pistas dentro de capacidad y descanso equilibrado en los escenarios de prueba |
| Incidencias | Género pendiente, número impar, reserva, bloqueo, grupo invertido, incorporación y retirada, pista retirada, conservación de ronda iniciada/finalizada: comprobados |
| Clasificación | Puntos, victorias, pérdidas, empates, igualdad de puestos, diferencia media y cálculo de compatibilidad; puntuación validada |
| Sesión / copias | Pausa/reanudación, resultados obligatorios o cierre autorizado, JSON válido y rechazo de copia con jugador duplicado; restauración después de recargar en Chrome |
| Navegador | Chrome for Testing headless 151, Playwright. Entrar desde catálogo, cargar ejemplo, confirmar género, sortear, generar, puntuar las seis pistas, cerrar ronda, aviso primera vuelta, ranking, descargar XLSX/CSV/JSON, recargar, retirar temporalmente una participante, recalcular y recuperar backup: ejecutados |
| WhatsApp / distribución | Copia al portapapeles de ronda; se leyó el texto desde Chrome. Corrección manual de dos rotativos entre pistas pendientes manteniendo la ronda jugada; comprobada |
| Informe PDF | Se ejecutó la acción de impresión y se verificó el informe HTML generado; se produjo un PDF mediante Chromium en el entorno de prueba. En producción, el diálogo nativo permite Guardar como PDF. |
| Excel nuevo | Descarga desde Chrome; 16 hojas; 24 jugadores, 72 partidos previstos y 6 resultados de prueba; integridad ZIP, XML bien formado, orden de elementos Open XML, apertura por openpyxl y reapertura/conversión con LibreOffice Calc sin error |
| Excel anterior | 12 hojas exportadas desde el estado de demostración de Open Play; integridad ZIP, XML y lectura openpyxl |
| Navegación / responsive | Siete páginas actuales, anchos 1366, 820, 390 y 320 px en modo nocturno: sin desbordamiento horizontal en estado inicial; navegación e idiomas existentes y tema persistente comprobados. En la nueva modalidad, comprobación móvil 390 px con ronda real iniciada. |
| Errores | Ningún error de consola, de JavaScript o HTTP en las rutas y flujo ejercitados |
| Accesibilidad automática | axe-core 4.10.3: 14 vistas iniciales (siete páginas en modo día/noche) y seis estados del módulo (preview, ronda día/noche, participantes, estadísticas, ranking) sin infracciones para las etiquetas WCAG 2 A/AA, 2.1 A/AA y 2.2 AA activadas, después de corregir errores encontrados. No es una certificación. |
| GitHub Pages | Se comprobaron rutas reales, enlaces locales y recursos relativos; se ejecutó vía servidor estático local. No se ha desplegado ni modificado el repositorio. |

## Matriz de rotación y rendimiento del motor (semilla 1234567)
Los tiempos son orientativos, medidos en este entorno en una única ejecución de generación, sin renderizar interfaz ni exportar datos. No constituyen benchmark en móvil.

| Jugadores | Pistas | Rondas | Partidos | Repeticiones de compañero | Partidos por jugador | Descansos por jugador | ms de generación |
|---:|---:|---:|---:|---:|---|---|---:|
| 8 | 2 | 4 | 8 | 0 | 4 | 0 | 2.9 |
| 12 | 3 | 6 | 18 | 0 | 6 | 0 | 1.8 |
| 16 | 4 | 8 | 32 | 0 | 8 | 0 | 1.5 |
| 20 | 5 | 10 | 50 | 0 | 10 | 0 | 4.5 |
| 24 | 6 | 12 | 72 | 0 | 12 | 0 | 1.1 |
| 24 | 5 | 12 | 60 | 0 | 10 | 2 | 5.7 |
| 24 | 4 | 12 | 48 | 0 | 8 | 4 | 3.6 |
| 28 | 6 | 14 | 84 | 0 | 12 | 2 | 5.1 |
| 32 | 8 | 16 | 128 | 0 | 16 | 0 | 3.9 |
| 200 | 40 | 12 | 480 | 0 | 9–10 | 2–3 | 84.6 |
| 300 | 60 | 12 | 720 | 0 | 9–10 | 2–3 | 180.1 |

En la matriz de pruebas de Node se comprobó también que no hubiese descansos consecutivos donde la capacidad lo permitía (los nueve escenarios de 8–32 participantes de arriba).

## Evaluación por criterios de calidad
| Criterio | Evidencia y valoración |
|---|---|
| Visual y UX/UI | Identidad conservada, navegación directa, guía, tablero adaptado, proyección y tema día/noche. Revisiones visuales de capturas reales desktop/móvil. |
| Funcionalidad | Motor, calendario, resultados, clasificación, estadísticas, exportación y persistencia integrados y probados. |
| Exactitud matemática | Garantía de dos vueltas en caso completo; heurística de asignación de coste mínimo en casos parciales, no prueba de óptimo global. |
| Accesibilidad | Auditoría automatizada sin incidencias en los estados probados, etiquetas y foco visible; trabajo manual adicional para certificar WCAG 2.2 AA. |
| Responsive | Anchos 320/390/820/1366 probados en rutas iniciales y 390 en ronda activa; no se ha probado en dispositivos físicos. |
| Rendimiento | Motor medido hasta 300 jugadores; sin dependencias externas en ejecución. No se afirma puntuación Lighthouse ni latencia de render de miles de filas. |
| Fiabilidad y seguridad | Validación de datos, IDs, estados, copias, HTML escapado y resultados. No se ha hecho pentest ni auditoría de seguridad independiente. |
| Mantenibilidad | Módulo puro separado y código formateado, tests, guía de instalación; no hay migración arriesgada de arquitectura. |
| Compatibilidad | Chrome probado, Excel estructuralmente validado y Calc probado; falta Microsoft Excel de escritorio, Safari y Firefox reales. |
| Valor de portafolio | Proyecto original ampliado con algoritmo determinista, restricciones y calidad demostrada con evidencias; no se asigna 10/10 sin revisión independiente. |

## Límites / verificaciones pendientes
- La primera versión de la nueva modalidad está en español. Las páginas previas mantienen español/inglés; los accesos nuevos se traducen. Traducir toda la interfaz nueva es una ampliación pendiente.
- En la jornada de prueba no se ha disputado un torneo físico. Las fechas/hora de llegada informativas requieren confirmación de asistencia por el organizador. Ausencias, sustituciones o correcciones excepcionales pueden romper la igualdad inicial o la rotación estricta; el motor informa y no modifica resultados previos. No existe diversidad garantizada de rivales incompatible con esas reglas.
- Se permite reconfigurar grupos/pistas entre rondas; la clasificación por grupo usa la asignación actual y el papel de cada partido histórico queda congelado. Los criterios de desempate son cuatro ordenaciones predefinidas, no una composición libre de todos los criterios.
- Exportar PDF significa usar el diálogo de impresión/Guardar como PDF; no se ha añadido una biblioteca PDF al runtime. CSV organiza el informe en secciones; JSON es el formato de restauración.
- El sistema usa almacenamiento del navegador. La sincronización de pestañas no equivale a edición concurrente multiusuario o sincronización entre dispositivos. Descarga JSON regularmente, porque localStorage puede llenarse o borrarse. Importar copias de otras modalidades se hace en sus herramientas originales; no se mezclan formatos.
- Se necesita prueba manual con Microsoft Excel de escritorio (no disponible aquí), Safari/Firefox y dispositivos físicos. La auditoría axe no valida por sí sola el 100% de WCAG: falta lector de pantalla, pruebas de contraste en todos los estados/tamaños, navegación completa por teclado y usuario real. Se recomienda probar una jornada corta de 8–12 antes de utilizarlo en competición definitiva.
