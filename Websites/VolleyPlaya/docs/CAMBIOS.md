# Registro de cambios · 2026.12.26-rf.1

## Nueva modalidad (v1.0.0)
- Americano mixto — Rotación fija: asistente de preparación, participantes, pistas, sorteo y grupos, calendario y competición.
- Registro con ID único, alias, género, nivel, presencia y hora informativa de incorporación. Importar listas TXT/CSV y copias JSON.
- Sorteo reproducible, grupos equilibrados y bloqueo/asignación manual, roles invertibles, distribución inicial y confirmación.
- Rotación determinista en dos vueltas; planificación optimizada con descanso y restricciones cuando falta capacidad. Ajuste de rondas pendientes por cambios de pista/asistencia.
- Pistas visuales con etiquetas fijo/rotativo, siguiente destino, reloj, resultados reales, avisos, proyección y progreso.
- Puntuación individual, modos tiempo/puntos/sets, margen configurable, clasificación por grupos/género/general, estadísticas e historial.
- Excel 16 hojas, CSV, JSON, distribución y clasificación para WhatsApp, y PDF a través de impresión.
- Guardado local, recuperación, historial de torneos y validación de copias.

## Mejoras de la web existente
- Accesos directos a todas las modalidades desde inicio y enlaces al nuevo módulo desde el catálogo y Americano Open Play.
- Activación de los recursos de tema día/noche que ya existían en la carpeta, pero no estaban enlazados en las páginas. Preferencia guardada y compartida entre las siete páginas de la aplicación actual.
- Corrección de contraste en ayudas, tablero de señales, estados vacíos, marcador y pasos de Open Play; enlaces de pie subrayados y navegación responsive.
- Reparación compartida de orden de elementos Open XML: autoFilter antes de mergeCells. Se mantiene la exportación de 12 hojas del modo anterior.
- Actualización de la prueba de movimiento de «8» a «10» modos actuales. Antes fallaba la aserción del contador sin llegar a validar los anclajes; ahora se ejecutan y verifican todos los diez.
- La versión nueva añade un archivo VERSION a la raíz. El archivo legado `volleyplaya.html` y los motores de modalidades existentes permanecen intactos.
