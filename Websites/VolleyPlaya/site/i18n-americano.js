/* Offline Spanish / English copy for the guide and live organiser. */
window.VolleyI18nPacks ||= [];
const volleyAmericanoCopy={exact:{},patterns:[]};
window.VolleyI18nPacks.push(volleyAmericanoCopy);
volleyAmericanoCopy.patterns.push(
 [/^· Jornada iniciada con (\d+) competición\(es\) y (\d+) pistas\.$/,'· Session started with $1 competition(s) and $2 courts.'],
 [/^Conf\. (alta|media|baja)$/,(_,level)=>'Confidence: '+({alta:'high',media:'medium',baja:'low'}[level])],
 [/^(\d+) pistas$/,'$1 courts'],
 [/^Mixto requiere 2 mujeres y 2 hombres libres\. Ahora hay (\d+) mujeres y (\d+) hombres elegibles en (.+)\.$/,'Mixed play needs 2 available women and 2 available men. There are currently $1 women and $2 men eligible for $3.'],
 [/^Se necesitan cuatro jugadores libres de (.+)\. Disponibles: (\d+)\.$/,'Four available players are required for $1. Available: $2.'],
 [/^Pista (\d+) · (.+) finalizada ([\d–]+)\.$/,'Court $1 · $2 finished $3.'],
 [/^Pista (\d+) · (.+)$/,'Court $1 · $2'],
 [/^Pista (\d+) retirada al terminar\.$/,'Court $1 removed after its match.'],
 [/^Partido guardado\. Compatibilidad y clasificación actualizadas\.( Se asignó un nuevo partido\.)?$/,(_,assigned)=>'Match saved. Compatibility and standings updated.'+(assigned?' A new match was assigned.':'')],
 [/^Paso (\d+)$/,'Step $1'],[/^Pista (\d+)$/,'Court $1'],[/^Jugador (\d+)$/,'Player $1'],[/^Nivel (\d+)$/,'Level $1'],
 [/^Nombre jugador (\d+)$/,'Player $1 name'],[/^Género jugador (\d+)$/,'Player $1 gender'],[/^Categoría jugador (\d+)$/,'Player $1 category'],[/^Nivel jugador (\d+)$/,'Player $1 level'],
 [/^(.+) · participante (\d+)$/,'$1 · participant $2'],
 [/^En pista (\d+)( · saldrá)?$/,(_,n,out)=>'On court '+n+(out?' · leaving':'' )],
 [/^Jugando en pista (\d+)( · salida pendiente)?$/,(_,n,out)=>'Playing on court '+n+(out?' · leaving pending':'' )],
 [/^Competición (\d+)$/,'Competition $1'],[/^Competición · (.+)$/,'Competition · $1'],
 [/^Asignado (.+)$/,'Assigned $1'],[/^(\d+) min transcurridos$/,'$1 min elapsed'],
 [/^Pareja: (.+)$/,'Pair: $1'],[/^Pair: Sin datos$/,'Pair: No data'],
 [/^Pronóstico A (\d+)%$/,'Team A forecast $1%'],[/^(\d+) minutos$/,'$1 minutes'],
 [/^Puntos equipo A, pista (\d+)$/,'Team A points, court $1'],[/^Puntos equipo B, pista (\d+)$/,'Team B points, court $1'],
 [/^(\d+) competiciones configuradas$/,'$1 competitions configured'],[/^(\d+) esperas$/,'$1 waits'],
 [/^Confianza (alta|media|baja) · (\d+) partidos juntos$/,(_,level,n)=>'Confidence '+({alta:'high',media:'medium',baja:'low'}[level])+' · '+n+' matches together'],
 [/^Compañeros de (.+)$/,'Partners of $1'],[/^(\d+) partidos · (\d+)% victorias$/,'$1 matches · $2% wins'],
 [/^Conf\. (Alta|Media|Baja)$/,(_,level)=>'Confidence: '+({Alta:'High',Media:'Medium',Baja:'Low'}[level])],
 [/^Jornada iniciada con (\d+) competición\(es\) y (\d+) pistas\.$/,'Session started with $1 competition(s) and $2 courts.'],
 [/^Jornada cerrada el (.+)\. No se pueden añadir partidos\. Descarga el resumen en Excel\.$/,'Session closed on $1. No more matches can be added. Download the Excel summary.'],
 [/^Se ha alcanzado el fin de la jornada\. No se asignarán más partidos\. (\d+) partido\(s\) aún activo\(s\) pueden finalizar antes del resumen definitivo\.$/,'The session end time has been reached. No more matches will be assigned. $1 active match(es) can finish before the final summary.'],
 [/^Jornada programada: empieza el (.+)\. No se asignarán partidos hasta entonces\.$/,'Scheduled session: starts on $1. No matches will be assigned before then.'],
 [/^Hora límite (.+)\. Al llegar a esa hora se cerrarán las nuevas asignaciones, sin detener los partidos activos\.$/,'End time $1. New assignments stop then, while active matches can finish.'],
 [/^Cierre en curso: (\d+) partido\(s\) pendiente\(s\)\. Ya no se generarán nuevos encuentros\.$/,'Closing: $1 match(es) still active. No more matches will be generated.'],
 [/^Hay (\d+) pista\(s\) libre\(s\) y (\d+) jugadores disponibles\. Puedes generar otra asignación\.$/,'There are $1 free court(s) and $2 available players. You can generate another assignment.'],
 [/^¿Recuperar la copia del (.+)\? Esto reemplazará la jornada que tienes abierta en este navegador\.$/,'Restore the backup from $1? This replaces the session currently open in this browser.'],
 [/^¿Cerrar la jornada ahora\? Se detendrán las nuevas asignaciones\. Los (\d+) partidos que están jugando podrán terminar normalmente\.$/,'Close the session now? New assignments will stop. The $1 live matches may finish normally.'],
 [/^Se añadió la pista (\d+)\.$/,'Court $1 added.'],[/^La pista (\d+) se retirará al terminar su partido\.$/,'Court $1 will be removed after its match.'],[/^Pista (\d+) retirada\.$/,'Court $1 removed.'],
 [/^(\d+) partido\(s\) asignado\(s\) a pistas disponibles\.$/,'$1 match(es) assigned to available courts.'],
 [/^(.+) está disponible\.$/,'$1 is available.'],[/^(.+) queda fuera de nuevas asignaciones\.$/,'$1 is excluded from new assignments.'],
 [/^(.+) saldrá cuando termine su partido actual\.$/,'$1 will leave after the current match.'],[/^(.+) se retiró; se conserva su historial\.$/,'$1 has withdrawn; their history is preserved.'],
 [/^No fue posible recuperar la copia: (.+)$/,'The backup could not be restored: $1'],[/^No se pudo descargar la copia: (.+)$/,'The backup could not be downloaded: $1'],
 [/^Excel generado: (.+)\. Revisa la carpeta Descargas de tu navegador\.$/,'Excel generated: $1. Check your browser Downloads folder.'],[/^No se pudo generar el Excel: (.+)$/,'The Excel file could not be generated: $1'],
 [/^Pista (\d+) terminada: (.+)$/,'Court $1 finished: $2'],[/^(.+) Se asignó un nuevo partido\.$/,'$1 A new match was assigned.'],
 [/^● Finalizada\.$/,'Finished.'],[/^● Cierre en curso\.$/,'Closing.'],[/^● En juego\.$/,'In progress.'],[/^● Programada\.$/,'Scheduled.']
);
Object.assign(volleyAmericanoCopy.exact,Object.fromEntries(`
· Comienza el horario efectivo de la jornada.|· The scheduled session has started.
% victorias|Win %
Sin registrar – Sin registrar|Not recorded – Not recorded
● En juego|In progress
● Finalizada|Finished
● Cierre en curso|Closing
● Programada|Scheduled
Open · todos los niveles|Open · all skill levels
pista 1 = Masculino Oro, pista 2 = Femenino Plata y pista 3 = Abierto general. Puedes tener varias pistas por competición y reasignar cualquiera cuando quede libre. Si editas las reglas de una competición, se aplican a partidos futuros.|court 1 = Men's Gold, court 2 = Women's Silver and court 3 = Open. A competition can have several courts; reassign any court when it is free. Rule changes apply to future matches.
Compatibilidad|Compatibility
Resumen|Summary
Historial|History
Clasificación|Standings
Alta|High
Media|Medium
Baja|Low
Partidos|Matches
Puntos|Points
Pista|Court
Pareja:|Pair:
Pronóstico A|Team A forecast
Conf.|Confidence
Pista 1 = Masculino Oro, pista 2 = Femenino Plata y pista 3 = Abierto general. Puedes tener varias pistas por competición y reasignar cualquiera cuando quede libre. Si editas las reglas de una competición, se aplican a partidos futuros.|Court 1 = Men's Gold, court 2 = Women's Silver and court 3 = Open. A competition can have several courts; reassign any court when it is free. Rule changes apply to future matches.
Los descansos son oportunidades de asignación que el jugador pudo disputar pero no recibió. Una pista retrasada mantiene bloqueados a sus cuatro jugadores. Las franjas horarias son opcionales; la disponibilidad debe confirmarse.|Rests are assignment opportunities for which a player was eligible but was not selected. A delayed court keeps its four players assigned. Time slots are optional; availability must be confirmed.
La salida debe ser posterior a la llegada.|Departure must be after arrival.
Jugador guardado. El cambio afecta solamente futuras asignaciones.|Player saved. The change only affects future assignments.
Cierre manual del organizador|Manual closing by organiser
En contra|Against
Puntos a favor|Points scored
Puntos en contra|Points conceded
Indicador|Metric
Valor|Value
Descripción|Description
Jornada ID|Session ID
Identificador de esta jornada|Identifier for this session
Iniciada|Started
Fecha y hora de inicio registrada en el navegador|Start date and time recorded in the browser
Exportación|Export
Copia puntual, no sincronización|A snapshot, not synchronisation
Instantánea|Snapshot
No incluye cambios posteriores a la descarga|Excludes changes made after downloading
Jugadores inscritos|Registered players
Incluye retirados y pausados|Includes withdrawn and paused players
No están ocupados en pista|Not currently playing on court
Jugadores ocupados|Players on court
Reservados hasta finalizar el partido|Assigned until the match finishes
Competiciones activas|Active competitions
Simultáneas dentro de una jornada|Running simultaneously within one session
Pistas existentes|Existing courts
Incluye las pendientes de cierre|Includes courts pending removal
Historial con resultado|History with confirmed results
Marcadores no confirmados|Unconfirmed scores
Minutos por partido|Minutes per match
Duración orientativa; los minutos efectivos se calculan en Partidos|Estimated duration; actual minutes are calculated in Matches
Asignación automática|Automatic assignment
Solo cuando hay pista y jugadores elegibles|Only when a court and eligible players are available
Inicio previsto de jornada|Planned session start
Hora definida por el organizador|Time set by the organiser
No se asignan nuevos partidos a partir de esta hora|No new matches are assigned after this time
Comienzo efectivo del horario del evento|Actual start of the event schedule
Finalización efectiva|Actual end
Se registra cuando acaban los últimos partidos|Recorded when the final live matches end
Abierta|Open
Estado de cierre del evento|Event closing status
Motivo de cierre|Reason for closing
Automático o indicado por el organizador|Automatic or requested by the organiser
Duración efectiva (min)|Actual duration (min)
Tiempo transcurrido registrado|Recorded elapsed time
Nota de conservación|Backup reminder
Descarga este archivo antes de reiniciar|Download this file before restarting
El Excel es una copia, no una importación de la jornada|Excel is a snapshot, not a way to restore the session
Nivel inicial 1-5|Initial skill level 1–5
Índice de nivel actual|Current skill rating
Llegada prevista|Planned arrival
Salida prevista|Planned departure
Descansos estimados|Estimated rest opportunities
Categoría admitida|Eligible category
Estrategia|Strategy
Pistas actuales|Current courts
Situación|Status
Partido activo ID|Active match ID
Fecha y hora de asignación|Assignment date and time
Cierre pendiente|Closing pending
Partido ID|Match ID
Competición ID|Competition ID
Fecha y hora de finalización|Finish date and time
Duración min|Duration, min
Equipo A - J1|Team A - Player 1
Equipo A - J2|Team A - Player 2
Equipo B - J1|Team B - Player 1
Equipo B - J2|Team B - Player 2
Puntos A|Points A
Puntos B|Points B
Ganador|Winner
Probabilidad estimada A|Estimated win probability A
Marcador A (borrador)|Score A (draft)
Marcador B (borrador)|Score B (draft)
Estado de pista|Court status
Puesto|Place
Competición / ámbito|Competition / scope
Jugador ID|Player ID
Índice de nivel|Skill rating
Ámbito|Scope
Jugador A ID|Player A ID
Jugador B ID|Player B ID
Género A|Gender A
Género B|Gender B
Categoría A|Category A
Categoría B|Category B
Índice compatibilidad 0-100|Compatibility rating 0–100
Enfrentamientos|Meetings
Fecha y hora|Date and time
Movimiento|Activity
Concepto|Concept
Explicación|Explanation
Archivo de jornada|Session file
Una exportación crea un nuevo archivo .xlsx con el estado actual.|Each export creates a new .xlsx file with the current data.
Tiempos de partido|Match times
Asignación y finalización guardadas con el reloj real del dispositivo. Partidos históricos sin dato real se marcan Sin registro real.|Assignments and finishes use the device's real clock. Historical matches without a recorded time show No real record.
Fin de jornada|End of session
No hay nuevos partidos después del fin previsto o cierre manual; los activos pueden completarse.|No new matches after the planned end or manual closing; live matches can finish.
Repositorio GitHub|GitHub repository
El archivo se descarga en tu dispositivo. No se sube ni modifica el repositorio automáticamente.|The file downloads to your device. It is not uploaded and does not change the repository automatically.
Resultados en curso|Live results
Los resultados no finalizados se separan de los partidos oficiales.|Unfinished scores are kept separate from confirmed matches.
Puntuación individual|Individual scoring
Cada jugador recibe todos los puntos marcados por su equipo en cada partido terminado.|Each player receives all points scored by their team in every completed match.
Clasificación por competición|Standings by competition
Solo se incluyen partidos registrados dentro de esa competición.|Includes only matches recorded in that competition.
Porcentaje de victorias|Win percentage
Victorias / partidos jugados.|Wins / matches played.
Índice heurístico de 0 a 100 frente al nivel esperado; no es una garantía de victoria.|An approximate rating from 0 to 100 compared with expected skill; not a guarantee of winning.
Una pareja sin partidos previos no tiene índice observable de compatibilidad.|A pair with no previous matches has no observed compatibility rating.
Número de oportunidades de emparejamiento en las que un jugador elegible no fue seleccionado.|Number of pairing opportunities in which an eligible player was not selected.
Edición manual|Manual editing
Los cambios realizados en Excel no se importan a esta versión de la página.|Changes made in Excel cannot be imported into this version of the organiser.
Conserva el Excel descargado por si eliminas los datos del navegador. Excel no restaura la jornada en la web.|Keep the downloaded Excel file in case browser data is deleted. Excel does not restore an editable session.
Privacidad|Privacy
La generación se realiza dentro del navegador, sin enviar datos a un servidor externo.|Generated inside the browser, without sending data to an external server.
Sin registro real|No recorded time
Sí|Yes
No|No
`.trim().split('\n').map(line=>line.split('|'))));
Object.assign(volleyAmericanoCopy.exact,Object.fromEntries(`
Cómo jugar y manual de uso · Americano Open Play|How to play and user guide · Americano Open Play
Jugar · Americano Open Play|Play · Americano Open Play
Torneos · Parejas que cambian|Tournaments · Rotating partners
Parejas nuevas.|New partners.
Más juego.|More play.
Organiza una jornada de vóley playa con rotación de compañeros. Cada pista lleva su ritmo y cada persona suma sus propios puntos.|Run a beach volleyball session with rotating partners. Each court runs at its own pace and every player earns individual points.
Organizar mi jornada|Organise my session
Analizar compatibilidad|Explore compatibility
1 · Prepara|1 · Prepare
Registra personas, pistas y horario.|Register players, courts and times.
2 · Juega|2 · Play
Anota resultados y deja que roten las parejas.|Record scores and let the partners rotate.
3 · Aprende|3 · Learn
Consulta clasificación, compatibilidad y resumen.|Review standings, compatibility and the session summary.
El formato|The format
Paso a paso|Step by step
Dudas frecuentes|Common questions
Todo el contenido está aquí. Abre solo la explicación que necesites.|Everything is here. Open only the explanation you need.
Guía de rotaciones|Rotation guide
Organizar jornada|Organise a session
Herramientas de cambio de parejas|Partner rotation tools
Ayuda de Americano|Americano help
Tu jornada, a pie de pista. Prepara las rotaciones, anota los resultados y consulta cómo juega cada pareja.|Your courtside organiser. Set up rotations, record scores and explore each pair's performance.
Ver cómo funciona|See how it works
La compatibilidad se calcula al registrar partidos. Prepara la jornada o explora una demostración para conocer el análisis.|Compatibility is calculated from recorded matches. Set up your session or explore a demo to discover the analysis.
Cargando organizador…|Loading organiser…
Un sitio para aprender, organizar y jugar.|A place to learn, organise and play.
Volley Beach Santi · Un sitio para aprender, organizar y jugar.|Volley Beach Santi · A place to learn, organise and play.
Volver a torneos|Back to tournaments
Ayuda|Help
Guardar, recuperar y cambiar de dispositivo|Save, restore and switch devices
El progreso se guarda en este navegador. Descarga una copia JSON desde «Excel y datos» para continuar en otro dispositivo o recuperar la jornada; el Excel sirve para analizar y compartir.|Progress is saved in this browser. Download a JSON backup from “Excel and data” to continue on another device or restore your session; Excel is for analysis and sharing.
Usa una sola pestaña del Americano a la vez. No hay sincronización automática entre dispositivos. Los torneos por parejas fijas tienen su propio guardado.|Use one Americano tab at a time. Devices do not sync automatically. Fixed-pair tournaments have a separate save.
¿Qué es el formato Americano?|What is the Americano format?
Cada jugador se inscribe|Each player registers
Se registra con su nombre, género de inscripción, categoría y nivel de referencia.|Register with a name, entry gender, category and initial skill level.
Las parejas cambian|Partners rotate
El organizador no fija parejas para toda la jornada. El sistema busca variedad y equilibrio.|Partners are not fixed for the whole session. The system aims for variety and balance.
Los puntos son individuales|Points are individual
Cada persona suma los puntos de su equipo en cada partido que finaliza.|Each player receives their team's points from every completed match.
Los partidos continúan|Matches keep moving
Cuando una pista queda libre, recibe jugadores disponibles sin esperar a las demás.|When a court becomes free, available players can start without waiting for the other courts.
Una pista, cuatro personas|One court, four players
Resultado 21–17: Ana y Bruno ganan y suman|Result 21–17: Ana and Bruno win and each earn
21 puntos cada uno|21 points
; Carla y Diego reciben|; Carla and Diego each receive
17 cada uno|17 points
En el siguiente partido|In the next match
Pueden jugar|You could play
contra|against
El motor intenta evitar parejas y rivales repetidos, respetar las categorías y repartir las oportunidades de juego. No siempre es posible eliminar todas las repeticiones.|The system tries to avoid repeated partners and opponents, respect categories and share playing opportunities. Avoiding every repeat is not always possible.
El ranking puede ordenarse por puntos totales o por media de puntos por partido para comparar a quienes participan durante distintas horas.|Rank by total points or average points per match to compare players who attend for different lengths of time.
Modalidades y niveles, también simultáneos|Formats and levels, running together
Género de la competición|Competition gender
Femenino|Women's
Solo participan las jugadoras inscritas como mujeres.|Only players registered as women participate.
Masculino|Men's
Solo participan los jugadores inscritos como hombres.|Only players registered as men participate.
Mixto|Mixed
Cada pareja está formada por una mujer y un hombre. Una pista necesita dos mujeres y dos hombres disponibles.|Each pair has one woman and one man. A court needs two women and two men available.
Todos contra todos|All genders
Cualquier combinación de género; el algoritmo intenta equilibrar la fuerza de las parejas.|Any gender combination; the system tries to balance the pairs' strength.
Categorías por nivel|Skill categories
Bronce|Bronze
Participan únicamente jugadores inscritos en Bronce.|Only players registered in Bronze participate.
Plata|Silver
Participan únicamente jugadores inscritos en Plata.|Only players registered in Silver participate.
Oro|Gold
Participan únicamente jugadores inscritos en Oro.|Only players registered in Gold participate.
Abierto|Open
Incluye todos los niveles y procura equilibrar los equipos mediante el índice de nivel individual.|Includes every level and aims to balance teams using each player's skill rating.
Ejemplo de tres competiciones simultáneas:|Example of three simultaneous competitions:
Pista 1 · Masculino Oro; Pista 2 · Femenino Plata; Pista 3 · Abierto general. Un mismo jugador puede ser elegible para varias, pero no se le asignará a dos partidos activos a la vez.|Court 1 · Men's Gold; Court 2 · Women's Silver; Court 3 · Open. A player may be eligible for several competitions but is never assigned to two live matches at once.
Cómo usar la página, paso a paso|How to use the organiser, step by step
Indica cuántas pistas tienes|Enter your number of courts
Pulsa «Organizar jornada». En la primera pantalla usa los botones + y − para seleccionar cuántas pistas hay disponibles en ese momento.|Select “Organise a session”. On the first screen, use + and − to choose how many courts are currently available.
Cuenta a las personas presentes|Count the players present
Indica el número de jugadores con los que empezarás. No es necesario anticipar a todos los que llegarán durante el día.|Enter the number of players starting now. You do not need to predict everyone who may arrive later.
Registra nombre y nivel|Register names and skill levels
Escribe un nombre distinto para cada participante; selecciona mujer u hombre, Bronce/Plata/Oro y un nivel de 1 a 5. Si desconoces su nivel, puedes usar 3 como estimación inicial.|Enter a different name for each participant, select woman or man, Bronze/Silver/Gold and a level from 1 to 5. If unsure, start with an estimated level of 3.
Crea las competiciones|Create the competitions
Puedes dejar un único «Abierto general» o pulsar «Crear otra competición». Define nombre, modalidad, nivel y asigna cada pista a una competición.|Keep a single “Open competition” or select “Create another competition”. Set its name, format and level, then assign each court to a competition.
Comienza la jornada|Start the session
Configura también la fecha y el horario (por ejemplo, 13:00 a 16:00). Al comenzar, se generan partidos cuando el horario haya iniciado y haya cuatro jugadores elegibles.|Set the date and times too, for example 13:00 to 16:00. Matches are generated after the start time when four eligible players are available.
Registra los resultados|Record the scores
Cuando termine una pista, escribe el marcador y pulsa «Finalizar». Se registrará la hora real de finalización y quedarán libres los cuatro jugadores. La asignación guardó automáticamente la hora inicial.|When a court finishes, enter the score and select “Finish”. The actual end time is saved and all four players become available. The start time was saved automatically when the match was assigned.
Gestiona cambios sobre la marcha|Manage changes as you go
Desde «Jugadores» puedes añadir participantes, ponerlos en pausa, configurar una hora de salida o retirarlos. Desde «Pistas» puedes añadir o retirar pistas y cambiar su competición cuando estén libres.|In “Players”, add participants, pause them, set departure times or withdraw them. In “Courts”, add or remove courts and change their competition when they are free.
Consulta la evolución|Review progress
Si se llega a la hora prevista de fin, no se asignan nuevos partidos; los activos pueden terminar. También puedes pulsar «Finalizar jornada» antes de esa hora. Consulta el «Resumen» cuando no haya partidos en juego. En «Clasificación» consulta resultados globales o por competición. En «Compatibilidad» compara parejas en general o filtra por género, nivel y competición. En «Historial» consulta los marcadores anteriores.|At the planned end time, new assignments stop while active matches can finish. You can also select “End session” earlier. Open “Summary” when play has finished. In “Standings”, review overall or competition results. In “Compatibility”, compare pairs or filter by gender, level and competition. “History” shows previous scores.
Exporta una copia en Excel|Export an Excel copy
Al finalizar la jornada, consulta la pestaña «Resumen» para conocer el balance final. En «Organizar jornada» abre la pestaña «Excel y datos» y pulsa «Exportar jornada a Excel». Se descargará un único archivo .xlsx con jugadores, competiciones, pistas, resultados, clasificación, compatibilidad y actividad. Puedes volver a exportar para obtener una copia más reciente.|After the session, open “Summary” for the final results. In the organiser, open “Excel and data” and select “Export session to Excel”. One .xlsx file contains players, competitions, courts, results, standings, compatibility and activity. Export again whenever you need a newer copy.
Abrir el organizador|Open organiser
Disponibilidad, descansos y pistas retrasadas|Availability, rest and delayed courts
🏐 Pistas independientes|Independent courts
Si una pista termina y otra sigue jugando, la primera puede recibir cuatro personas libres. Los cuatro jugadores de la pista retrasada siguen bloqueados.|If one court finishes while another is still playing, four available players can use the free court. Players on the delayed court remain assigned to their match.
👤 Llegadas y salidas|Arrivals and departures
Puedes registrar nuevas personas cuando lleguen. Si alguien se marcha durante un encuentro, quedará retirado de futuras asignaciones al finalizarlo.|Register new players as they arrive. If someone leaves during a match, they are withdrawn from future assignments once it ends.
☕ Descansos y rotación|Rest and rotation
Las prioridades consideran descansos previos, encuentros jugados, compañeros repetidos y nivel. Los descansos se calculan solo si existía oportunidad de jugar en una competición elegible.|Priorities consider previous rests, matches played, repeated partners and skill level. Rest counts only when the player had an opportunity to play in an eligible competition.
Cómo se mide el rendimiento de una pareja|How pair performance is measured
Compatibilidad observada|Observed compatibility
Partidos juntos|Matches together
Se contabilizan encuentros en los que los dos jugadores formaron pareja.|Counts matches in which both players played as a pair.
Victorias y diferencia de puntos|Wins and point difference
Muestran cómo rindieron juntos.|Shows how they performed together.
Índice 0–100|Rating from 0 to 100
Compara resultados de la pareja frente a los esperados por el nivel de sus integrantes. Es una heurística orientativa.|Compares the pair's results with those expected from their individual skill ratings. It is an approximate guide.
Confianza baja, media o alta|Low, medium or high confidence
Indica cuántas observaciones respaldan la valoración. Sin encuentros compartidos aparece «Sin datos».|Shows how many observations support the rating. Pairs with no matches together display “No data”.
Filtros de análisis|Analysis filters
General|Overall
Todas las parejas y los partidos de la jornada.|All pairs and matches in the session.
Por género|By gender
Femenino, Masculino o parejas Mixtas.|Women's, men's or mixed pairs.
Por nivel|By level
Solo participantes Bronce, Plata u Oro.|Only Bronze, Silver or Gold players.
Por competición|By competition
Solo parejas y partidos disputados dentro de una competición específica.|Only pairs and matches within one specific competition.
El algoritmo también estima el nivel de cada persona, pero su predicción no garantiza quién ganará.|The system also estimates each player's skill level, but its predictions do not guarantee the winner.
Reglas básicas del vóley playa 2 vs 2|Basic rules for 2 vs 2 beach volleyball
Dos contra dos|Two against two
Cada equipo tiene dos jugadores sobre arena.|Each team has two players on sand.
Tres contactos por equipo|Three contacts per team
Cada equipo dispone de hasta tres toques para devolver el balón. En playa, un bloqueo cuenta como contacto del equipo.|Each team has up to three contacts to return the ball. In beach volleyball, a block counts as a team contact.
Punto en cada jugada|A point on every rally
Se suma un punto por cada jugada ganada, sin importar quién sirvió.|Every rally won earns a point, regardless of which team served.
Puntuación oficial de sets|Official set scoring
Los dos primeros sets se juegan a 21 y el decisivo a 15, con al menos dos puntos de diferencia.|The first two sets are played to 21 and the decider to 15, with at least a two-point lead.
Cambio de lado|Switching sides
Se cambia de lado cada 7 puntos totales en los primeros dos sets y cada 5 en el decisivo.|Teams switch sides every 7 total points in the first two sets and every 5 in the decider.
Adaptación para juego libre|Adapting for open play
El organizador puede acordar un único set o partidos cortos para rotar rápido; debe comunicar la regla a todos antes de comenzar.|The organiser may agree on one set or shorter matches for quicker rotations; tell every player the rules before play starts.
Consulta las|See the
Reglas Oficiales FIVB 2025–2028|FIVB Official Rules 2025–2028
. El Americano, las categorías Bronce/Plata/Oro y el ranking individual son normas organizativas de esta aplicación, no categorías deportivas oficiales FIVB.|. Americano, Bronze/Silver/Gold categories and individual rankings are organisational rules in this app, not official FIVB sporting categories.
Preguntas frecuentes|Frequently asked questions
¿Puedo gestionar Masculino Oro y Femenino Plata a la vez?|Can I manage Men's Gold and Women's Silver at the same time?
Sí. Crea las dos competiciones y asigna al menos una pista a cada una. Puedes añadir un Abierto en otra pista simultáneamente.|Yes. Create both competitions and assign at least one court to each. You can also add an Open competition on another court.
¿Una persona puede jugar en dos competiciones?|Can someone play in two competitions?
Puede ser elegible para varias competiciones según su género y categoría. Sin embargo, nunca estará en dos partidos activos simultáneamente.|Players may be eligible for several competitions based on their gender and category, but are never assigned to two live matches at once.
¿Qué sucede si una pista termina antes que otra?|What happens when one court finishes before another?
Se pueden registrar los resultados de esa pista y generar otro partido inmediatamente. Los participantes de las otras pistas siguen bloqueados.|Record that court's result and generate another match straight away. Players on the other courts remain assigned to their matches.
¿Y si una pista deja de estar disponible?|What if a court becomes unavailable?
Si está libre se retira al instante. Si está ocupada, se marca para retirarse cuando termine el partido.|A free court is removed immediately. An occupied court is marked for removal once its match ends.
¿Qué sucede si faltan personas de una categoría?|What if a category does not have enough players?
La pista permanece libre hasta que haya cuatro personas elegibles. Para Mixto, hacen falta dos mujeres y dos hombres.|The court remains free until four eligible players are available. Mixed play requires two women and two men.
¿Puedo volver a clasificar a un jugador de Bronce a Plata?|Can I reclassify a player from Bronze to Silver?
Sí. Edita su ficha desde Jugadores. El cambio solo afecta su elegibilidad para futuros partidos y su nivel estimado; los resultados anteriores no se alteran.|Yes. Edit their profile in Players. This changes their eligibility for future matches and estimated skill rating; previous results are preserved.
¿Qué pasa cuando llega la hora final de la jornada?|What happens at the session's end time?
Se bloquean nuevas asignaciones, pero los partidos en curso pueden terminar. La jornada se cierra cuando finaliza el último partido y entonces aparece el resumen definitivo.|New assignments stop, but live matches may finish. The session closes when the last match ends, then the final summary appears.
¿Cómo se guardan las horas de los partidos?|How are match times saved?
Al asignar un partido se registra la fecha y hora del dispositivo. Al finalizar y confirmar el resultado se guarda la fecha y hora de cierre; ambas aparecen en Historial y Excel. No se utiliza un reloj simulado.|The device date and time are recorded when a match is assigned. Confirming its final score saves the end time. Both appear in History and Excel. Times are real, not simulated.
¿Cómo descargo todos los datos en un archivo Excel?|How do I download everything in one Excel file?
Entra en «Organizar jornada» → «Excel y datos» → «Descargar archivo Excel». El archivo contiene distintas hojas dentro de un único libro .xlsx. No hace falta Excel instalado para generar la descarga; sí necesitarás un programa compatible para abrirlo.|Open “Organise a session”, then “Excel and data” and “Download Excel file”. One .xlsx workbook contains several sheets. You do not need Excel installed to generate it, but you need a compatible app to open it.
¿Cómo guardo mis avances?|How do I save my progress?
La aplicación guarda los datos automáticamente en este navegador cuando está permitido. Además, en «Excel y datos» puedes descargar una copia de seguridad JSON y recuperarla más adelante o en otro dispositivo. El Excel es una exportación para analizar y compartir; no sirve para restaurar una jornada editable.|The app saves automatically in this browser when permitted. In “Excel and data”, download a JSON backup to restore later or on another device. Excel is for analysis and sharing; it cannot restore an editable session.
De la guía a la pista.|From the guide to the court.
Empieza tu jornada y vuelve aquí cuando necesites ayuda.|Start your session and return here whenever you need help.
Abrir organizador|Open organiser
`.trim().split('\n').map(line=>line.split('|'))));
Object.assign(volleyAmericanoCopy.exact,Object.fromEntries(`
Pistas|Courts
Jugadores|Players
Registro|Registration
Competiciones|Competitions
Horario|Schedule
Paso 1 · instalación|Step 1 · courts
¿Cuántas pistas hay disponibles?|How many courts are available?
Comienza por el número de pistas que puedes utilizar ahora mismo.|Start with the number of courts you can use right now.
pistas|courts
Podrás añadir o retirar pistas a lo largo del día. Cada una funciona de forma independiente.|You can add or remove courts throughout the day. Each runs independently.
Paso 2 · participantes|Step 2 · players
¿Cuántos jugadores empiezan?|How many players are starting?
Solo cuenta a las personas que están listas para inscribirse ahora. Otras podrán llegar después.|Count only the players ready to register now. Others can arrive later.
jugadores|players
Puedes comenzar con cero participantes. Los partidos necesitan al menos cuatro personas elegibles.|You can start with no players. Matches require at least four eligible participants.
Paso 3 · registro|Step 3 · registration
Registra los jugadores|Register your players
Indica nombre, modalidad de inscripción, categoría y nivel inicial. Los horarios son opcionales y también se pueden ajustar después.|Enter each player's name, entry gender, category and initial level. Arrival and departure times are optional and can be changed later.
✦ Nombres de ejemplo|Sample names
Vaciar nombres|Clear names
No hay jugadores iniciales. Puedes añadirlos cuando empiece la jornada.|There are no starting players. Add them once the session begins.
Nivel 1 = principiante · 3 = intermedio · 5 = avanzado. El nivel se recalcula gradualmente con los resultados.|Level 1 = beginner · 3 = intermediate · 5 = advanced. Ratings gradually adjust with results.
Paso 4 · varias competiciones|Step 4 · competitions
Organiza categorías simultáneas|Run categories at the same time
Crea una o varias competiciones. Cada una tiene su modalidad y nivel. Después asigna una competición a cada pista.|Create one or more competitions, each with its own format and skill level. Then assign a competition to each court.
Nombre de la competición|Competition name
Modalidad|Format
Categoría|Category
Quitar|Remove
＋ Crear otra competición|Create another competition
Asignación inicial de pistas|Initial court assignments
Puedes dejar dos pistas en una categoría y otra pista en otra. Más tarde podrás reasignarlas cuando estén libres.|Assign two courts to one category and another court to a different one. You can reassign free courts later.
Paso 5 · horario de la jornada|Step 5 · session times
¿A qué hora comienza y termina?|When does the session start and end?
Indica la fecha y la hora previstas de inicio y fin. Ejemplo: de 13:00 a 16:00. La web utilizará la hora real del dispositivo.|Enter the planned start and end date and time, for example 13:00 to 16:00. The organiser uses the device's real clock.
Inicio de jornada|Session start
Fin previsto de jornada|Planned session end
Regla de cierre:|Closing rule:
al alcanzar la hora final no se iniciarán partidos nuevos. Los partidos en curso serán los últimos y podrán finalizar normalmente. También podrás ordenar el cierre manualmente.|no new matches start after the end time. Live matches can finish normally. You can also close the session manually.
← Atrás|Back
Continuar →|Continue
▶ Comenzar jornada|Start session
Ayuda y demostración|Help and demo
También para principiantes|Beginner friendly
Una jornada, muchas modalidades|One session, many formats
✓ Masculino, Femenino, Mixto o Todos contra todos.|Men's, women's, mixed or all genders.
✓ Bronce, Plata, Oro o Abierto.|Bronze, Silver, Gold or Open.
✓ Varias competiciones activas a la vez.|Run several competitions at once.
✓ Nadie ocupa dos pistas simultáneamente.|No player is assigned to two courts at once.
✓ La compatibilidad aprende con los resultados.|Compatibility develops from match results.
Ver la guía paso a paso|Open the step-by-step guide
¿Quieres probarlo sin configurar nada?|Want to try it without setting anything up?
✦ Cargar demo de 3 competiciones|Load a three-competition demo
Mixto · pareja mujer + hombre|Mixed · woman + man pair
Abierto · todos los niveles|Open · all skill levels
Mixto · variedad y equilibrio|Mixed · variety and balance
Americano clásico · variedad|Classic Americano · variety
Equilibrar nivel|Balance skill levels
Mujer|Woman
Hombre|Man
Abierto general|Open competition
Masculino Oro|Men's Gold
Femenino Plata|Women's Silver
Sin registrar|Not recorded
Finalizada|Finished
Cierre en curso|Closing
Programada|Scheduled
En juego|In progress
Fin del horario previsto|Planned end time reached
Hora límite alcanzada: no se asignarán más partidos; los que están en curso podrán terminar.|End time reached: no more matches will be assigned; live matches may finish.
Comienza el horario efectivo de la jornada.|The scheduled session has started.
Jornada cerrada: todos los partidos en curso han terminado.|Session closed: all live matches have finished.
Formato de copia no reconocido.|Backup format not recognised.
La copia no contiene una jornada completa.|The backup does not contain a complete session.
El archivo supera los límites de seguridad.|The file exceeds the safety limits.
Hay datos de jugadores no válidos.|Some player data is invalid.
Hay partidos sin estructura válida.|Some match data has an invalid structure.
Hay identificadores duplicados.|Some identifiers are duplicated.
Un participante está asignado de forma incorrecta.|A participant is incorrectly assigned.
Configuración incompleta.|Incomplete configuration.
Guardado automáticamente en este navegador|Saved automatically in this browser
No se puede guardar en este navegador: descarga una copia JSON|This browser cannot save your data: download a JSON backup
Registra ambos marcadores con números enteros, sin empate.|Enter both scores as whole numbers, with no tie.
Nueva competición|New competition
Escribe todos los nombres o reduce el número inicial de jugadores.|Enter every name or reduce the starting player count.
Hay nombres repetidos. Usa nombres distintos para identificarlos.|Some names are repeated. Use different names to identify each player.
Comprueba el inicio y el fin de la jornada: la hora final debe ser posterior a la inicial.|Check the session times: the end must be after the start.
Demostración cargada: tres competiciones simultáneas y resultados ficticios.|Demo loaded: three simultaneous competitions with fictional results.
Jornada iniciada. Puedes modificar pistas, competiciones y participantes sin reiniciar.|Session started. Change courts, competitions and participants without restarting.
◷ Inicio previsto:|Planned start:
⌁ Fin previsto:|Planned end:
◉ Ahora:|Now:
Ver resumen final|View final summary
Retirado|Withdrawn
En pausa|Paused
Fuera de horario|Outside availability
Disponible|Available
Sin competición|No competition
Retiro pendiente|Removal pending
Retrasada|Delayed
Jugando|Playing
Libre|Free
Sin duración previa|No previous duration
Equipo A|Team A
Equipo B|Team B
Marcador|Score
✓ Finalizar|Finish match
Quitar retraso|Clear delay
◷ Retraso|Delayed
Cancelar retiro|Cancel removal
Retirar pista al terminar|Remove court after this match
Pista disponible|Court available
＋ Asignar partido|Assign match
Retirar pista|Remove court
Asignar esta pista a|Assign this court to
La jornada ha finalizado.|The session has ended.
Ya no se asignan partidos nuevos.|No new matches are being assigned.
La jornada aún no ha comenzado.|The session has not started yet.
Siguiente acción|Next action
La jornada está cerrada. Revisa el resumen y descarga el Excel definitivo.|The session is closed. Review the summary and download the final Excel file.
Ver resumen final →|View final summary
Ver resumen provisional|View provisional summary
La jornada está programada. Se comenzará a asignar cuando llegue la hora prevista.|The session is scheduled. Assignments begin at the planned start time.
Revisar participantes|Review participants
Asignar pistas libres →|Assign free courts
Las pistas están jugando o faltan participantes elegibles. Registra cada resultado cuando termine un partido.|Courts are occupied or more eligible players are needed. Record each result when its match finishes.
Gestionar disponibilidad|Manage availability
Para empezar hacen falta una pista libre y cuatro jugadores elegibles para su competición.|To start, you need a free court and four players eligible for its competition.
Revisar jugadores →|Review players
Control de pistas|Court management
La jornada utiliza horas reales. Cada partido conserva inicio y fin, y los últimos terminan aunque se alcance la hora de cierre.|The session uses real times. Every match retains its start and end time; live matches can finish after the closing time.
＋ Añadir pista|Add court
■ Finalizar jornada|End session
Pistas operativas|Available courts
Jugadores activos|Active players
Partidos terminados|Completed matches
Rotaciones automáticas|Automatic rotations
Las competiciones con filtros más específicos se asignan primero para reservar a sus participantes elegibles.|Competitions with more specific filters are assigned first to reserve their eligible players.
Asignar al liberar|Assign when a court is free
↻ Asignar pistas libres|Assign free courts
Duración prevista:|Estimated duration:
Pistas en juego|Live courts
No hay pistas. Añade una para empezar.|There are no courts. Add one to start.
Jugadores disponibles|Available players
Todos están ocupados o no disponibles.|Everyone is playing or unavailable.
Un jugador puede pertenecer a varias competiciones elegibles, pero nunca aparecerá en dos partidos activos al mismo tiempo.|A player may be eligible for several competitions, but is never assigned to two live matches at once.
Actividad|Activity
Sin movimientos todavía.|No activity yet.
Competiciones simultáneas|Simultaneous competitions
Puedes llevar Femenino y Masculino al mismo tiempo o combinar categorías y un Abierto general.|Run women's and men's competitions at once, or combine categories with an Open competition.
＋ Nueva competición|New competition
Libres elegibles|Eligible and available
Partidos acabados|Completed matches
En curso|In progress
Editar reglas|Edit rules
Eliminar|Delete
Ejemplo:|Example:
Participantes|Participants
Altas, pausas, salida prevista y nivel. Las estadísticas sobreviven a las salidas.|Add players, pause availability, set departures and skill levels. Statistics remain after players leave.
＋ Registrar jugador|Register player
Nombre|Name
Género|Gender
Nivel estimado|Estimated skill rating
Jugados|Played
Descansos|Rest opportunities
Estado|Status
Acciones|Actions
Editar|Edit
Salir|Withdraw
Pausar|Pause
Activar|Activate
General · todos los jugadores|Overall · all players
Por género · Femenino|By gender · Women's
Por género · Masculino|By gender · Men's
Por género · Parejas mixtas|By gender · Mixed pairs
Por nivel · Bronce|By level · Bronze
Por nivel · Plata|By level · Silver
Por nivel · Oro|By level · Gold
Selecciona dos jugadores distintos.|Select two different players.
Sin datos|No data
No hay partidos de esta pareja para el filtro elegido.|This pair has no matches for the selected filter.
Índice orientativo de compatibilidad|Indicative compatibility rating
Confianza|Confidence
Victorias|Wins
Diferencia media|Average point difference
Compatibilidad entre parejas|Pair compatibility
Filtra por género, categoría de nivel, una competición específica o la jornada completa.|Filter by gender, skill category, a specific competition or the whole session.
Mostrar compatibilidades de|Show compatibility for
Los filtros de género y nivel seleccionan jugadores. El filtro por competición, además, utiliza solo los partidos registrados en esa competición.|Gender and level filters select players. The competition filter also limits results to matches recorded in that competition.
Comparar dos participantes|Compare two participants
Jugador A|Player A
Jugador B|Player B
Este índice compara resultados conjuntos con los esperados por su nivel y rivales. No es una probabilidad de victoria ni una medida concluyente con pocas partidas.|This rating compares joint results with those expected from the pair's level and opponents. It is not a win probability or a conclusive measure with few matches.
Sin parejas con resultados para este filtro.|No pair results for this filter.
Matriz de compatibilidad|Compatibility matrix
Toca una casilla para analizar la pareja. «—» significa que todavía no hay datos en este filtro.|Select a cell to analyse that pair. “—” means there is no data for this filter yet.
Jugador|Player
Podio individual|Individual podium
Podio individual · provisional|Individual podium · provisional
Según el filtro y el orden de esta clasificación. Si hay empate, acuerda el desempate antes de entregar las medallas.|Based on this ranking's filter and order. Resolve ties before awarding medals.
Empate por resolver|Tie to resolve
Sin suficientes resultados|Not enough results
Jornada completa|Whole session
Clasificación individual|Individual standings
Puedes comparar el ranking global o únicamente una competición.|Compare the overall ranking or a single competition.
Competición|Competition
Ordenar por|Sort by
Puntos por partido|Points per match
Puntos acumulados|Total points
Partidos|Matches
Puntos|Points
Diferencia|Difference
Puntos/partido|Points/match
No hay partidos finalizados en este filtro.|No completed matches for this filter.
La media por partido permite comparar asistentes con diferentes duraciones de participación. El nivel estimado se calcula globalmente, no solo a partir del filtro de clasificación.|Points per match lets you compare players who attend for different lengths of time. Estimated skill is calculated globally, not only from the ranking filter.
Resumen de jornada|Session summary
Balance del evento y resultados por competición, disponibles para exportar a Excel.|Session overview and competition results, ready to export to Excel.
↓ Exportar resumen a Excel|Export summary to Excel
Ver podio individual|View individual podium
Partidos finalizados|Completed matches
Jugadores que participaron|Players who took part
Duración de jornada|Session duration
Horario y cierre|Schedule and closing
Inicio previsto|Planned start
Fin previsto|Planned end
Inicio efectivo|Actual start
Fin efectivo|Actual end
Causa del cierre|Reason for closing
Duración media por partido|Average match duration
Sin datos reales|No recorded times
Balance de jugadores|Player overview
Inscritos|Registered
Partidos aún activos|Matches still active
Participaciones totales|Total match appearances
Puntos anotados (equipos)|Points scored by teams
Jugadores que descansaron|Players who rested
Jugador con más puntos|Highest-scoring player
Resultados por competición|Results by competition
Duración media|Average duration
Jornada finalizada: el Excel contiene el cierre definitivo, con fecha y hora de cada partido registrado.|Session finished: the Excel file contains final results, with the date and time of every recorded match.
Resumen provisional: se actualizará hasta que terminen los partidos activos y la jornada quede cerrada.|Provisional summary: it updates until the last active match finishes and the session closes.
Excel y datos|Excel and data
Descarga una copia completa de esta jornada en un único archivo Excel (.xlsx).|Download a complete copy of this session in one Excel workbook (.xlsx).
↓ Exportar jornada a Excel|Export session to Excel
Partidos en curso|Live matches
Descarga de jornada|Session download
Todo en un mismo libro|Everything in one workbook
El archivo contiene el estado de las pistas, los jugadores y todas las competiciones, además de clasificaciones, partidos y estadísticas de parejas.|The file contains court status, players and every competition, plus standings, matches and pair statistics.
Formato .xlsx · compatible con Microsoft Excel|.xlsx format · compatible with Microsoft Excel
↓ Descargar archivo Excel|Download Excel file
Funciona sin servidor.|Works without a server.
El navegador genera el Excel directamente. No necesitas cuenta de Microsoft, conexión con OneDrive ni bibliotecas externas.|Your browser generates the Excel file directly. No Microsoft account, OneDrive connection or external library is needed.
Hojas incluidas|Included sheets
Clasificacion|Standings
Ranking categorias|Category standings
Rivales|Opponents
Guia Excel|Excel guide
Un archivo por jornada.|One file per session.
Cada descarga Excel es una copia del estado actual; no sobrescribe archivos anteriores ni actualiza el repositorio.|Each Excel download is a snapshot of the current data; it does not overwrite previous files or update the repository.
Protección de datos|Data protection
Guardar o recuperar esta jornada|Save or restore this session
Los datos se guardan automáticamente en este navegador. Para continuar en otro dispositivo o recuperarlos después de limpiar el navegador, utiliza una copia JSON. El Excel es para analizar y compartir, no para recuperar el estado editable.|Data is saved automatically in this browser. Use a JSON backup to continue on another device or restore after clearing browser data. Excel is for analysis and sharing, not restoring editable data.
Copia de seguridad|Backup
↓ Descargar copia de seguridad (.json)|Download backup (.json)
↑ Recuperar jornada (.json)|Restore session (.json)
Selecciona copia de seguridad JSON|Select a JSON backup
Antes de iniciar una jornada nueva, descarga el Excel final y, si quieres poder editarla en el futuro, guarda también una copia JSON.|Before starting a new session, download the final Excel file and keep a JSON backup if you want to edit the session again.
Historial completo|Full match history
Cada resultado conserva la competición y las reglas con las que se asignó.|Each result retains the competition and rules used when it was assigned.
vs.|vs.
No hay resultados todavía.|No results yet.
Ficha de participante|Participant profile
Editar jugador|Edit player
Nuevo jugador|New player
Nombre completo|Full name
Nivel inicial|Initial skill level
Disponibilidad|Availability
Llegada prevista (opcional)|Planned arrival (optional)
Salida prevista (opcional)|Planned departure (optional)
Cancelar|Cancel
Guardar jugador|Save player
Editar competición|Edit competition
Categorías simultáneas|Simultaneous categories
Ej. Masculino Oro|E.g. Men's Gold
Modalidad de género|Gender format
Nivel admitido|Eligible skill level
Prioridad de emparejamiento|Pairing priority
Una competición se puede asociar a una o varias pistas. Los cambios solo afectarán los partidos que todavía no hayan comenzado.|Assign a competition to one or more courts. Changes only affect matches that have not started yet.
Guardar competición|Save competition
▦ Pistas|Courts
◈ Competiciones|Competitions
♙ Jugadores|Players
♡ Compatibilidad|Compatibility
▥ Clasificación|Standings
◷ Historial|History
▤ Resumen|Summary
↓ Excel y datos|Excel and data
Sección de la jornada|Session section
Secciones del organizador|Organiser sections
ORGANIZAR|ORGANISE
ANALIZAR|ANALYSE
FINALIZAR|FINISH
? Manual para principiantes|Beginner's guide
↓ Excel|Excel
Nueva jornada|New session
Género de inscripción|Entry gender
Nivel|Skill level
Hora de llegada|Arrival time
Hora de salida|Departure time
⚠ Este navegador no permite guardar esta jornada. Descarga una copia de seguridad JSON desde «Excel y datos».|This browser cannot save your session. Download a JSON backup from “Excel and data”.
Pista reasignada. Los partidos anteriores permanecen guardados.|Court reassigned. Previous matches are preserved.
Asignación automática activada.|Automatic assignment enabled.
Asignación automática desactivada.|Automatic assignment disabled.
Duración actualizada para futuros partidos.|Duration updated for future matches.
El archivo supera los 5 MB.|The file exceeds 5 MB.
Jornada restaurada desde copia de seguridad.|Session restored from backup.
Esta jornada está cerrada. Consulta el resumen o exporta el Excel.|This session is closed. Review the summary or export the Excel file.
Copia de seguridad descargada. Consérvala para restaurar esta jornada.|Backup downloaded. Keep it to restore this session.
El módulo Excel no está disponible.|The Excel module is unavailable.
El organizador ordenó el cierre: sin nuevos partidos.|The organiser requested closing: no new matches.
Cierre solicitado. Registra los últimos resultados antes de obtener el resumen definitivo.|Closing requested. Record the last scores before opening the final summary.
Jornada finalizada: ya puedes consultar el resumen.|Session finished: the summary is ready.
Pista añadida. Selecciona primero la competición y se asignará el partido.|Court added. Select its competition first to assign a match.
Pista añadida.|Court added.
Se canceló el retiro de la pista.|Court removal cancelled.
Estado de retraso actualizado; los jugadores siguen bloqueados.|Delay status updated; players remain assigned to their match.
No hay pistas y jugadores elegibles suficientes en las competiciones asignadas.|The assigned competitions do not have enough available courts and eligible players.
Nuevo partido asignado.|New match assigned.
La jornada no admite más asignaciones por su horario o por cierre.|The session cannot accept more assignments because of its schedule or closing status.
Competición eliminada; su historial sigue guardado.|Competition deleted; its history is preserved.
Escribe el nombre de la competición.|Enter the competition name.
Ya existe una competición con ese nombre.|A competition with that name already exists.
Competición guardada. Asigna una pista libre para disputar sus partidos.|Competition saved. Assign a free court to play its matches.
Escribe el nombre del jugador.|Enter the player's name.
Hay otro participante con ese nombre.|A participant with that name already exists.
¿Empezar una jornada nueva? Se reemplazará la jornada actual en este navegador. Antes, descarga el Excel final y una copia JSON si deseas recuperarla.|Start a new session? This replaces the current session in this browser. Download the final Excel file and a JSON backup first if you want to restore it.
Puedes configurar una jornada nueva.|You can set up a new session.
`.trim().split('\n').map(line=>line.split('|'))));
