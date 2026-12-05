/* English copy for tournament formats, fixed pairs and the set scoreboard. */
(() => {
  const exact=Object.fromEntries([
  [
    "Eliminación directa (Single Elimination)",
    "Single elimination"
  ],
  [
    "Rapidez",
    "Fast play"
  ],
  [
    "Recreativo y finales rápidas",
    "Recreational events and quick finals"
  ],
  [
    "Cada derrota elimina al equipo. El ganador de la final es campeón.",
    "Each defeat knocks a team out. The winner of the final is the champion."
  ],
  [
    "Sortea o siembra el cuadro; si faltan equipos para una potencia de dos, asigna pases libres antes de empezar. Juega octavos, cuartos, semifinales y final según el tamaño del cuadro.",
    "Draw or seed the bracket. If the number of teams is not a power of two, assign byes before the tournament starts. Play a round of 16, quarterfinals, semifinals and a final as required by the bracket size."
  ],
  [
    "Con 8 equipos se disputan 8 partidos en total al incluir el partido por el bronce. Los perdedores de semifinales juegan por el tercer puesto.",
    "With 8 teams, there are 8 matches including the bronze medal match. The semifinal losers play for third place."
  ],
  [
    "Oro y plata: ganador y perdedor de la final. Bronce: ganador del partido entre los perdedores de semifinales. Con 3 equipos, el equipo eliminado antes de la final es tercero.",
    "Gold and silver: the winner and loser of the final. Bronze: the winner of a match between the semifinal losers. With 3 teams, the team eliminated before the final finishes third."
  ],
  [
    "recreativo y finales rápidas.",
    "recreational events and quick finals."
  ],
  [
    "Doble eliminación (Double Elimination)",
    "Double elimination"
  ],
  [
    "Segunda oportunidad",
    "A second chance"
  ],
  [
    "Competitivo",
    "Competitive events"
  ],
  [
    "La primera derrota envía al cuadro de perdedores; la segunda elimina.",
    "The first defeat sends a team to the losers bracket; the second knocks it out."
  ],
  [
    "Conecta cada derrota del cuadro principal con su cruce en el cuadro de perdedores. Los ganadores de ambos cuadros se enfrentan en la gran final.",
    "Connect each defeat in the winners bracket to its match in the losers bracket. The winners of both brackets meet in the grand final."
  ],
  [
    "En la variante estricta, si gana el finalista del cuadro de perdedores se repite la final: ambos tienen entonces una derrota. Publica previamente si usas otra regla.",
    "In strict double elimination, if the team from the losers bracket wins the grand final, another final is played because both teams now have one defeat. Publish any alternative rule before play starts."
  ],
  [
    "Oro y plata: ganador y perdedor de la final definitiva. Bronce: perdedor de la última ronda del cuadro de perdedores. Si hay repetición de la gran final, espera a su resultado para anunciar oro y plata.",
    "Gold and silver: the winner and loser of the deciding final. Bronze: the loser of the last losers-bracket round. If the grand final is reset, wait for that result before announcing gold and silver."
  ],
  [
    "competitivo.",
    "competitive events."
  ],
  [
    "Fase de grupos (Pool Play)",
    "Pool play"
  ],
  [
    "Más partidos",
    "More matches"
  ],
  [
    "Eventos grandes",
    "Large events"
  ],
  [
    "Los equipos juegan todos contra todos dentro de su grupo y se ordenan por resultados.",
    "Teams play everyone in their own pool and are ranked by their results."
  ],
  [
    "Distribuye los equipos en grupos equilibrados, programa cada pareja una vez y publica los criterios de desempate. Decide antes del inicio si termina con clasificación o continúa con playoffs.",
    "Create balanced pools, schedule every pairing once and publish the tiebreak rules. Decide before the tournament whether it ends with the standings or continues to playoffs."
  ],
  [
    "Un grupo de 3 disputa 3 partidos y cada equipo juega 2. A diferencia de una liga completa, no todos se enfrentan a todos los inscritos.",
    "A pool of 3 plays 3 matches, with 2 matches per team. Unlike a full league, not every team meets every entrant."
  ],
  [
    "Sin playoffs, los tres primeros de la clasificación final reciben oro, plata y bronce. Con varios grupos, programa una fase final común para decidir el podio general; la posición dentro de un grupo no basta.",
    "Without playoffs, the top three in the final standings receive gold, silver and bronze. With several pools, schedule a shared final stage to decide the overall podium; a position within one pool is not enough."
  ],
  [
    "eventos grandes.",
    "large events."
  ],
  [
    "Modified Pool Play (MPP)",
    "Modified Pool Play (MPP)"
  ],
  [
    "Grupos adaptados",
    "Adapted pools"
  ],
  [
    "Eventos con siembra previa",
    "Events with prior seeding"
  ],
  [
    "Adapta los cruces de grupo para obtener una clasificación con menos encuentros que un todos contra todos.",
    "Adapts pool matchups to produce standings with fewer matches than a full round robin."
  ],
  [
    "Publica la variante y coloca los cabezas de serie por ranking. Una variante de 4 equipos empieza con 1º–4º y 2º–3º; después se enfrentan ganadores entre sí y perdedores entre sí, con un cruce decisivo si hace falta.",
    "Publish the variant and place seeds by ranking. One 4-team variant starts with 1st–4th and 2nd–3rd, followed by winners against winners and losers against losers, with a deciding match if required."
  ],
  [
    "No existe un único calendario MPP universal. Define los cruces y las plazas de clasificación; repartir equipos por ranking, por sí solo, no describe un MPP.",
    "There is no single universal MPP schedule. Define the matchups and qualifying places; seeding teams by ranking alone does not describe an MPP format."
  ],
  [
    "Define en las bases una fase final que resuelva los tres puestos. Oro y plata salen de la final; el bronce se decide entre los perdedores de semifinales. Si la variante termina en una clasificación única, usa sus tres primeros tras resolver todos los empates.",
    "Define a final stage that settles all three podium places. Gold and silver come from the final; bronze is decided between the semifinal losers. If the variant ends with one overall table, use its top three after resolving every tie."
  ],
  [
    "eventos con siembra previa.",
    "events with prior seeding."
  ],
  [
    "Round Robin completo",
    "Full round robin"
  ],
  [
    "Todos contra todos",
    "Everyone plays everyone"
  ],
  [
    "Torneos pequeños y ligas cortas",
    "Small tournaments and short leagues"
  ],
  [
    "Todos los equipos inscritos se enfrentan entre sí. La clasificación refleja toda la liga.",
    "Every entered team plays every other team. The standings cover the whole league."
  ],
  [
    "Programa una vuelta completa y ordena por victorias y los desempates publicados. Decide si el primero es campeón o habrá una fase final adicional.",
    "Schedule a complete round robin and rank teams by wins and the published tiebreak rules. Decide whether the leader becomes champion or an additional final stage is played."
  ],
  [
    "Con n equipos hay n × (n − 1) / 2 partidos por vuelta. Con 6 equipos son 15 partidos y 5 por equipo.",
    "With n teams, there are n × (n − 1) / 2 matches per round robin. With 6 teams, that means 15 matches and 5 per team."
  ],
  [
    "Sin playoffs, oro, plata y bronce corresponden a los tres primeros de la liga tras aplicar los desempates. Si añades semifinales y final, incluye un partido por el bronce entre los perdedores de semifinales.",
    "Without playoffs, gold, silver and bronze go to the top three in the league after applying the tiebreaks. If you add semifinals and a final, include a bronze match between the semifinal losers."
  ],
  [
    "torneos pequeños y ligas cortas.",
    "small tournaments and short leagues."
  ],
  [
    "Round Robin parcial + Final Four",
    "Partial round robin + Final Four"
  ],
  [
    "Clasificación y semifinales",
    "Standings and semifinals"
  ],
  [
    "Universitario y eventos cortos",
    "University events and short tournaments"
  ],
  [
    "Una fase parcial o de grupos produce un ranking general; los cuatro mejores juegan el título.",
    "A partial round robin or pool stage produces an overall ranking; the best four teams play for the title."
  ],
  [
    "Publica rivales y número de partidos por equipo. Tras la fase inicial, cruza 1º–4º y 2º–3º; los ganadores disputan la final.",
    "Publish each team’s opponents and number of matches. After the opening stage, pair 1st–4th and 2nd–3rd; the winners play the final."
  ],
  [
    "Si los grupos tienen distinto tamaño, compara mediante un criterio normalizado publicado antes del torneo. Rivales distintos pueden afectar la comparación.",
    "If pools differ in size, compare teams using a normalized rule published before the tournament. Different opponents can affect the comparison."
  ],
  [
    "Oro: ganador de la final. Plata: perdedor de la final. Bronce: ganador del partido entre los perdedores de las dos semifinales. Reserva ese encuentro en el calendario.",
    "Gold: the winner of the final. Silver: the loser of the final. Bronze: the winner of the match between the two semifinal losers. Reserve a place for it in the schedule."
  ],
  [
    "universitario y eventos cortos.",
    "university events and short tournaments."
  ],
  [
    "Formato suizo (Swiss System)",
    "Swiss system"
  ],
  [
    "Rivales de rendimiento similar",
    "Opponents with similar results"
  ],
  [
    "Eventos grandes y clasificatorios",
    "Large events and qualifiers"
  ],
  [
    "Se juegan varias rondas sin eliminación temprana; los cruces dependen de las victorias acumuladas.",
    "Several rounds are played without early elimination; matchups depend on accumulated wins."
  ],
  [
    "Fija el número de rondas. Tras cada ronda, empareja equipos con resultados similares evitando repetir rival. Con número impar, reparte los descansos sin repetirlos cuando sea posible.",
    "Set the number of rounds. After each round, pair teams with similar results and avoid repeat opponents. With an odd number of teams, share out byes and avoid repeat byes where possible."
  ],
  [
    "Publica desempates, tratamiento del descanso y si habrá playoffs. Los cruces de la siguiente ronda se calculan al cerrar los resultados de la anterior.",
    "Publish the tiebreak rules, treatment of byes and whether playoffs will be held. The next round is paired after the previous round’s results are complete."
  ],
  [
    "Sin playoffs, anuncia los tres primeros de la clasificación tras la última ronda y todos los desempates. Con semifinales y final, oro y plata salen de la final y el bronce de un partido entre los perdedores de semifinales.",
    "Without playoffs, announce the top three after the last round and all tiebreaks. With semifinals and a final, gold and silver come from the final and bronze from a match between the semifinal losers."
  ],
  [
    "eventos grandes y clasificatorios.",
    "large events and qualifiers."
  ],
  [
    "Liga con playoffs",
    "League with playoffs"
  ],
  [
    "Temporada y fase final",
    "Regular season and finals"
  ],
  [
    "Clubes y ligas",
    "Clubs and leagues"
  ],
  [
    "La liga regular determina la clasificación y las plazas para una fase final eliminatoria.",
    "The regular season determines the standings and qualifying places for a knockout stage."
  ],
  [
    "Organiza una o más vueltas, fija cuántos equipos clasifican y establece las fechas de playoffs. Para cuatro clasificados: 1º–4º, 2º–3º y final.",
    "Schedule one or more round robins, set the number of qualifiers and choose playoff dates. With four qualifiers, play 1st–4th, 2nd–3rd and a final."
  ],
  [
    "A diferencia de una fase parcial, la temporada tiene un calendario regular. Define si los playoffs son a partido único o por series.",
    "Unlike a partial stage, the season follows a regular schedule. Define whether playoffs use single matches or a series."
  ],
  [
    "Oro y plata se deciden en la final de playoffs. Los perdedores de semifinales disputan un partido o serie por el bronce, según las bases; no asignes el tercero solo por su posición en la liga regular.",
    "Gold and silver are decided in the playoff final. The semifinal losers play a bronze match or series according to the event rules; do not award third place solely from regular-season standings."
  ],
  [
    "clubes y ligas.",
    "clubs and leagues."
  ],
  [
    "Doble eliminación PLUS (DE+)",
    "Double elimination PLUS (DE+)"
  ],
  [
    "Clasificación completa",
    "Complete placement ranking"
  ],
  [
    "Competitivo",
    "Competitive events"
  ],
  [
    "Añade partidos de posición a una doble eliminación para ordenar todos los puestos.",
    "Adds placement matches to double elimination to rank every finishing position."
  ],
  [
    "Prepara el cuadro principal y el de perdedores; añade cruces entre equipos eliminados en la misma fase para resolver sus posiciones.",
    "Prepare the winners and losers brackets, then add placement matches between teams eliminated at the same stage."
  ],
  [
    "DE+ es una denominación de organización con variantes. Publica cada cruce de posición y reserva tiempo y pistas para esos partidos adicionales.",
    "DE+ is an organizer’s label with different variants. Publish every placement match and allow enough court time for the additional games."
  ],
  [
    "Oro y plata: ganador y perdedor de la final definitiva. Bronce: perdedor de la última ronda del cuadro de perdedores. Los cruces adicionales resuelven los puestos restantes sin cambiar ese podio.",
    "Gold and silver: the winner and loser of the deciding final. Bronze: the loser of the last losers-bracket round. Additional placement matches settle the remaining positions without changing that podium."
  ],
  [
    "competitivo.",
    "competitive events."
  ],
  [
    "Consolación paralela (Overflow / Side Bracket)",
    "Parallel consolation (overflow / side bracket)"
  ],
  [
    "Partidos adicionales",
    "Additional matches"
  ],
  [
    "Recreativo",
    "Recreational events"
  ],
  [
    "Un cuadro secundario ofrece partidos sin dar acceso al título principal.",
    "A secondary bracket provides extra matches without a route to the main title."
  ],
  [
    "Define quién entra, cuándo se incorpora y si la consolación será una liga o una eliminatoria. Mantén su clasificación separada de la principal.",
    "Define who enters, when they join and whether consolation uses a league or knockout bracket. Keep its standings separate from the main competition."
  ],
  [
    "El mínimo se refiere a 2 equipos en la consolación, además de los participantes necesarios para el cuadro principal. Aceptar inscripciones tardías depende de las bases.",
    "The minimum refers to 2 teams in consolation, in addition to the entrants needed for the main bracket. Late entries depend on the event rules."
  ],
  [
    "Anuncia un podio propio de consolación, separado del principal. En eliminatoria, final para oro y plata y partido entre los perdedores de semifinales para el bronce; en liga, los tres primeros de la tabla. Con solo 2 equipos no hay tercer puesto.",
    "Announce a separate consolation podium. In a knockout bracket, use a final for gold and silver and a match between semifinal losers for bronze; in a league, use the top three. With only 2 teams, there is no third place."
  ],
  [
    "recreativo.",
    "recreational events."
  ],
  [
    "King of the Court (KOTC)",
    "King of the Court (KOTC)"
  ],
  [
    "Rotación y exhibición",
    "Rotation and exhibition"
  ],
  [
    "Eventos especiales",
    "Special events"
  ],
  [
    "Las parejas rotan entre el lado retador, el lado del rey y la cola. Solo el lado del rey suma puntos.",
    "Pairs rotate between the challenger side, king side and queue. Only the king side scores points."
  ],
  [
    "Fija duración, orden de entrada y eliminaciones. Si el rey gana el rally, suma y permanece; si pierde, el retador pasa al lado del rey y entra la siguiente pareja de la cola.",
    "Set the duration, entry order and elimination rules. If the king wins the rally, it scores and stays; if it loses, the challenger becomes king and the next pair enters from the queue."
  ],
  [
    "Ganar como retador permite ocupar el lado del rey, sin sumar ese rally. Define quién saca, cómo se resuelven empates y qué ocurre al terminar el tiempo.",
    "Winning as a challenger earns the king side without scoring that rally. Define serving, tiebreaks and what happens when time expires."
  ],
  [
    "Ordena a los equipos de la ronda final por puntos obtenidos en el lado del rey: primero oro, segundo plata y tercero bronce. Publica el desempate y resuélvelo antes de anunciar el podio; no mezcles puntos de rondas con distinta duración.",
    "Rank teams in the final round by points scored on the king side: first receives gold, second silver and third bronze. Publish and resolve the tiebreak before announcing the podium; do not combine points from rounds of different durations."
  ],
  [
    "eventos especiales.",
    "special events."
  ],
  [
    "Grupos → Eliminación directa",
    "Pools → single elimination"
  ],
  [
    "Partidos garantizados y final rápida",
    "Guaranteed matches and a quick finish"
  ],
  [
    "Torneos medianos",
    "Medium-sized tournaments"
  ],
  [
    "La fase de grupos asegura encuentros iniciales; después, una derrota elimina del cuadro final.",
    "The pool stage guarantees opening matches; after that, one defeat knocks a team out of the final bracket."
  ],
  [
    "Publica cuántos clasifican por grupo y los cruces entre grupos. Completa la clasificación y juega cuartos, semifinales y final según las plazas disponibles.",
    "Publish the number of qualifiers from each pool and the crossover matchups. Finish the standings, then play quarterfinals, semifinals and a final according to the number of places."
  ],
  [
    "A diferencia del Final Four, puede clasificar un número distinto de cuatro equipos y usar cruces por puesto de grupo en vez de un ranking general.",
    "Unlike a Final Four, this can qualify a number other than four teams and pair them by pool position instead of an overall ranking."
  ],
  [
    "Oro y plata: ganador y perdedor de la final. Bronce: ganador del partido entre los perdedores de semifinales. El tercer puesto se juega después de las semifinales y antes o junto a la final.",
    "Gold and silver: the winner and loser of the final. Bronze: the winner of the match between semifinal losers. Play for third place after the semifinals, before or alongside the final."
  ],
  [
    "torneos medianos.",
    "medium-sized tournaments."
  ]
]);
  const add=entries=>Object.assign(exact,Object.fromEntries(entries));
  // Additional interface translations are kept together below.
  add([
    ['Torneo y marcador · Volley Beach Santi','Tournament and scoreboard · Volley Beach Santi'],
    ['Cambio de parejas · Volley Beach Santi','Rotating partners · Volley Beach Santi'],
    ['Saltar al contenido','Skip to content'],['Santi · A pie de pista','Santi · Courtside'],
    ['Entrenar','Training'],['Torneos','Tournaments'],['Marcador','Scoreboard'],
    ['Principal','Main navigation'],['Enlaces al pie','Footer links'],['Modalidades de competición','Competition types'],
    ['Organiza con parejas fijas','Organize with fixed pairs'],['Parejas fijas.','Fixed pairs.'],['Un mismo equipo.','One team, together.'],
    ['Prepara los grupos, anota resultados y resuelve las semifinales, la final y el bronce. Cada pareja juega junta durante todo el torneo.','Create pools, record results and play the semifinals, final and bronze match. Each pair stays together throughout the tournament.'],
    ['Parejas fijas','Fixed pairs'],['Cambio de parejas','Rotating partners'],['Liga autonómica / liga local','Regional / local league'],
    ['Todo, en tres pasos.','Everything in three steps.'],
    ['Configura el torneo, juega los grupos y decide los tres puestos del podio.','Set up the tournament, play the pool stage and decide all three podium places.'],
    ['Cómo organizar el torneo','How to organize the tournament'],['Prepara el torneo','Set up the tournament'],['Elige el formato y registra a las parejas.','Choose the format and register the pairs.'],
    ['Anota los resultados','Record the results'],['La clasificación se actualiza al jugar.','Standings update as you play.'],
    ['Resuelve el podio','Decide the podium'],['Semifinales, final y partido por el bronce.','Semifinals, a final and a bronze match.'],
    ['Elegir formato: compara las 12 opciones','Choose a format: compare all 12 options'],
    ['Prepara tu torneo','Set up your tournament'],
    ['Empieza con grupos y Final Four si quieres una fase final sencilla. Las cuatro opciones de esta lista se generan automáticamente.','Start with pools and a Final Four for a straightforward final stage. All four options in this list are generated automatically.'],
    ['Consultar todos los formatos','View all formats'],['Equipos','Teams'],['Equipo','Team'],['Formato','Format'],
    ['Grupos → Final Four (semifinales, final y bronce)','Pools → Final Four (semifinals, final and bronze)'],
    ['Grupos → Final Four','Pools → Final Four'],['Oro y plata → Final Four','Gold and silver → Final Four'],
    ['Todos a doble eliminación','Double elimination for all'],['Oro y plata → Doble eliminación','Gold and silver → double elimination'],
    ['Parejas inscritas','Registered pairs'],
    ['Escribe un nombre de pareja o los nombres de sus dos jugadores.','Enter a pair name or the names of its two players.'],
    ['Nombre de los equipos','Team names'],['Acciones del torneo','Tournament actions'],
    ['Crear grupos','Create pools'],['Volver a crear grupos','Recreate pools'],['Crear fase final','Create final stage'],['Nuevo torneo','New tournament'],
    ['Escribe los nombres y crea los grupos para empezar.','Enter the names and create pools to get started.'],
    ['Tu progreso se guarda en este navegador.','Your progress is saved in this browser.'],
    ['Guardado automáticamente en este navegador.','Automatically saved in this browser.'],
    ['El navegador no permite guardar. Mantén esta pestaña abierta para conservar el progreso.','This browser cannot save your progress. Keep this tab open to retain it.'],
    ['Rellenar este torneo con ejemplos','Fill this tournament with sample results'],
    ['Se rellenan los partidos pendientes de este torneo. Los resultados de ejemplo se guardan aquí y se pueden corregir después.','Pending matches in this tournament will be filled in. Sample results are saved here and can be edited afterwards.'],
    ['Completar grupos de ejemplo','Fill in sample pool results'],['Completar fase final de ejemplo','Fill in sample final-stage results'],
    ['Partidos y clasificación','Matches and standings'],
    ['Introduce los puntos de ambas parejas. No se admiten empates. La clasificación usa victorias, diferencia de puntos y puntos a favor.','Enter both pairs’ points. Draws are not allowed. The standings use wins, point difference and points scored.'],
    ['Clasificación, desempates y plazas de la fase final','Standings, tiebreaks and final-stage places'],
    ['Si persiste el empate, se ordena por nombre del equipo. Acuerda estas reglas antes de jugar.','If teams remain tied, they are ordered by team name. Agree these rules before play starts.'],
    ['Para formar la fase final se prioriza el puesto dentro del grupo. Entre equipos del mismo puesto, se comparan victorias, diferencia de puntos, puntos a favor y, si todo sigue igual, el nombre.','Final-stage qualification prioritizes pool position. Teams in the same position are compared by wins, point difference, points scored and, if still tied, name.'],
    ['Se comparan cifras totales, incluso si los grupos tienen distinto tamaño. En Final Four clasifican los cuatro primeros de esa lista; en oro y plata se aplica por separado a cada categoría.','Totals are compared even when pools differ in size. The first four on that list qualify for the Final Four; in gold and silver, this is applied separately to each category.'],
    ['Cruces y podio','Bracket and podium'],
    ['Los ganadores de semifinales juegan por el título. Los perdedores juegan por el tercer puesto.','Semifinal winners play for the title. Semifinal losers play for third place.'],
    ['Marcador para un set','Single-set scoreboard'],['Cada punto','Every point'],['cuenta.','counts.'],
    ['Lleva un set punto a punto, corrige un resultado y recibe el aviso de cambio de campo. Puedes usarlo sin crear un torneo.','Score a set point by point, correct a result and receive reminders to switch ends. You can use this without creating a tournament.'],
    ['Tipo de set','Set type'],['Set a 21 · cambio cada 7 puntos','Set to 21 · switch every 7 points'],['Desempate a 15 · cambio cada 5 puntos','Tiebreak to 15 · switch every 5 points'],
    ['Lado izquierdo','Left side'],['Lado derecho','Right side'],['Lado izquierda','Left side'],['Lado derecha','Right side'],['Izquierda','Left'],['Derecha','Right'],
    ['Confirmar cambio de lado','Confirm switch of ends'],['Deshacer último punto','Undo last point'],['Reiniciar marcador','Reset scoreboard'],
    ['Gana quien alcanza el objetivo con dos puntos de ventaja. Este marcador es independiente de los resultados del torneo.','The first team to reach the target with a two-point lead wins. This scoreboard is separate from the tournament results.'],
    ['Control','Overview'],['Resumen del set','Set summary'],['Historial de puntos','Point history'],['Nos vemos en la arena.','See you on the sand.'],['Volley Beach Santi · Aprende en pareja. Juega en equipo.','Volley Beach Santi · Learn as a pair. Play as a team.'],
    ['Compañeros distintos · puntuación individual','Different partners · individual scoring'],['Cambia de pareja.','Change partners.'],['Sigue sumando.','Keep scoring.'],
    ['Inscripción individual, compañeros diferentes y puntos para cada persona. Organiza las pistas, equilibra los partidos y consulta cómo funciona cada pareja.','Individual registration, different partners and points for each person. Manage courts, balance matches and see how each partnership performs.'],
    ['Una sola herramienta, varias formas de jugar.','One tool, several ways to play.'],
    ['Entra al organizador, elige las pistas y registra a los participantes. Después podrás elegir cómo rotan las parejas.','Open the organizer, choose your courts and register the players. Then choose how the pairs rotate.'],
    ['Variar compañeros','Meet different partners'],['Americano clásico','Classic Americano'],
    ['La inscripción es individual y los compañeros cambian. Prioriza jugar con parejas y rivales diferentes.','Players enter individually and change partners. The aim is to play with different partners and against different opponents.'],
    ['Empezar una jornada','Start a session'],['Elige la estrategia «Americano clásico · variedad» al configurar la competición.','Choose “Classic Americano · variety” when setting up the competition.'],
    ['Equilibrar partidos','Balance matches'],['Rotación equilibrada','Balanced rotation'],
    ['Combina el nivel de los participantes para formar parejas equilibradas. Puedes separar categorías y modalidades.','Uses player levels to create balanced pairs. You can separate categories and competition types.'],
    ['Organizar por nivel','Organize by level'],['Selecciona «Equilibrar nivel» cuando prepares la competición.','Choose “Balance skill levels” when setting up the competition.'],
    ['Pistas independientes','Independent courts'],
    ['Cada pista recibe participantes disponibles cuando termina, sin esperar a las demás. Admite llegadas, descansos y salidas.','Each court receives available players when its match ends, without waiting for the others. Arrivals, breaks and departures are supported.'],
    ['Gestionar las pistas','Manage courts'],['Resultados individuales','Individual results'],['Clasificación y compatibilidad','Standings and compatibility'],
    ['Consulta puntos totales o media por partido, el podio individual y los resultados de cada pareja. El índice es orientativo y necesita partidos compartidos.','View total points or points per match, the individual podium and each pair’s results. The index is a guide and requires matches played together.'],
    ['Ver compatibilidad','View compatibility'],['Guía completa de uso','Full user guide'],['Guía de formatos: cómo combinar fases y rotaciones','Format guide: combine stages and rotations'],
    ['Una estructura de grupos, liga o eliminatorias puede servir para planificar fases. Si cambias los compañeros, publica antes cómo se asignan las parejas y cómo se trasladan los puntos individuales. Los cuadros de eliminación por sí solos no generan rotaciones.','Pools, leagues and knockout brackets can help you plan stages. If partners change, publish how pairs are formed and how individual points carry over. Knockout brackets alone do not generate partner rotations.'],
    ['Elige con criterio','Choose with confidence'],['Elige la forma de jugar.','Choose how to play.'],
    ['Compara el objetivo, los equipos necesarios y la forma de decidir el podio. Abre solo el formato que te interese.','Compare the aim, teams needed and how the podium is decided. Open only the format you want to explore.'],
    ['¿Quieres empezar rápido?','Want to get started quickly?'],
    ['Elige grupos y Final Four: semifinales, final y bronce. También puedes generar doble eliminación. Los demás formatos incluyen una guía para organizarlos.','Choose pools and a Final Four: semifinals, final and bronze. You can also generate double elimination. The other formats include an organizing guide.'],
    ['Buscar un formato','Find a format'],['Ej.: grupos, liga, suizo…','E.g. pools, league, Swiss…'],['Mostrar','Show'],['Los 12 formatos','All 12 formats'],['Disponibles en el generador','Available in the generator'],['Guías de organización manual','Manual organizing guides'],
    ['Cómo organizarlo','How to organize it'],['Podio · 1.º, 2.º y 3.º','Podium · 1st, 2nd and 3rd'],['Ten en cuenta','Keep in mind'],['Ideal para:','Best for:'],['Usar este formato','Use this format'],
    ['No hay coincidencias. Prueba otro nombre o selecciona «Los 12 formatos».','No matches found. Try another name or choose “All 12 formats”.'],
    ['Comparar los 12 formatos en una tabla','Compare all 12 formats in a table'],['Comparativa de formatos','Format comparison'],['Objetivo, equipos y uso habitual','Aim, teams and typical use'],['Objetivo','Aim'],['Mínimo orientativo','Suggested minimum'],['Uso habitual','Typical use'],
    ['Antes de empezar: reglas y podio','Before you start: rules and podium'],
    ['Publica puntuación, calendario, descansos y desempates antes del primer partido. Reserva tiempo para la final y el bronce; en KOTC fija también la duración de cada ronda.','Publish scoring, the schedule, breaks and tiebreaks before the first match. Allow time for the final and bronze match; for KOTC, also set the duration of each round.'],
    ['Los mínimos son referencias prácticas de organización. Para un podio de tres necesitas al menos 3 equipos; con solo 2, anuncia oro y plata y marca el bronce como «No se disputa».','These minimums are practical organizing guidelines. A three-place podium needs at least 3 teams; with only 2, announce gold and silver and mark bronze as “Not played”.'],
    ['Consulta las estructuras para combinar fases. El organizador Americano / Open Play gestiona los cambios de pareja.','Explore structures for combining stages. The Americano / Open Play organizer handles partner changes.'],
    ['Las eliminatorias, grupos y ligas no definen por sí solos los cambios de compañeros. Publica el criterio de rotación y la clasificación individual antes de aplicarlos.','Knockout brackets, pools and leagues do not define partner changes on their own. Publish the rotation rules and individual ranking method before using them.'],
    ['Los cuatro mejores pasan a dos semifinales, final y partido por el bronce.','The top four advance to two semifinals, a final and a bronze match.'],
    ['Los dos primeros de cada grupo van a oro; el resto, a plata. Los cuatro mejores de cada categoría juegan su podio.','The top two in each pool enter gold; the rest enter silver. The top four in each category compete for its podium.'],
    ['Todos pasan a la fase final. Dos derrotas eliminan; la gran final se repite si es la primera derrota del ganador de la llave principal.','Everyone advances to the final stage. Two defeats mean elimination; the grand final is reset if it is the winners-bracket champion’s first defeat.'],
    ['Los dos primeros de cada grupo van a oro; el resto, a plata. Cada categoría disputa su cuadro de doble eliminación.','The top two in each pool enter gold; the rest enter silver. Each category plays its own double-elimination bracket.'],
    ['Tienes cambios sin aplicar: los grupos actuales conservan sus equipos y su formato. Vuelve a crearlos para aplicar los cambios.','You have unapplied changes: the current pools keep their teams and format. Recreate them to apply your changes.'],
    ['Genera los grupos para ver partidos y clasificación.','Create pools to see the matches and standings.'],
    ['El partido no puede terminar empatado. Corrige el resultado.','A match cannot end in a draw. Correct the result.'],
    ['Jugados','Played'],['Victorias','Wins'],['Diferencia de puntos','Point difference'],['Puntos a favor','Points scored'],
    ['Fase oro','Gold division'],['Fase plata','Silver division'],['Doble eliminación','Double elimination'],
    ['Primero genera la fase de grupos.','Create the pool stage first.'],
    ['Completa o simula todos los partidos de grupos antes de crear eliminatorias.','Complete or simulate every pool match before creating the knockout stage.'],
    ['No hay suficientes equipos para crear la fase final.','There are not enough teams to create the final stage.'],
    ['Fase final creada. Los cuatro mejores de cada categoría juegan semifinales; los ganadores van a la final y los perdedores al partido por el bronce.','Final stage created. The top four in each category play semifinals; winners reach the final and losers play for bronze.'],
    ['Fase final creada. Anota resultados en Ganadores y Perdedores.','Final stage created. Enter results in the winners and losers brackets.'],
    ['Partidos pendientes completados con ejemplos. Revisa los resultados y crea la fase final.','Pending matches filled with sample results. Review them and create the final stage.'],
    ['Fase final simulada parcialmente.','Final stage partially simulated.'],
    ['1.º · Oro','1st · Gold'],['2.º · Plata','2nd · Silver'],['3.º · Bronce','3rd · Bronze'],
    ['No se disputa · menos de 3 equipos','Not played · fewer than 3 teams'],['No se disputa · menos de 3 equipos.','Not played · fewer than 3 teams.'],['Pendiente de resultados','Awaiting results'],
    ['Completa los grupos y crea la llave final.','Complete the pools and create the final bracket.'],['Corrige el empate para decidir quién avanza.','Correct the draw to decide who advances.'],['Pendiente de las semifinales','Awaiting the semifinals'],
    ['Semifinales','Semifinals'],['Finales','Finals'],['Final','Final'],['No se disputan con solo dos equipos.','Not played with only two teams.'],
    ['🥇 Final · 1.º y 2.º puesto','🥇 Final · 1st and 2nd place'],['🥉 Partido por el 3.º puesto','🥉 Third-place match'],
    ['Ganador de semifinal 1','Winner of semifinal 1'],['Ganador de semifinal 2','Winner of semifinal 2'],['Perdedor de semifinal 1','Loser of semifinal 1'],['Perdedor de semifinal 2','Loser of semifinal 2'],
    ['El perdedor de la semifinal obtiene el bronce.','The semifinal loser receives bronze.'],['Formato:','Format:'],['Oro y plata · doble eliminación','Gold and silver · double elimination'],['Todos · doble eliminación','All teams · double elimination'],
    ['Fase ganadores','Winners bracket'],['Fase perdedores','Losers bracket'],['Ganadores inicial','Winners · opening round'],['Perdedores inicial','Losers · opening round'],
    ['Completa la fase de ganadores para abrir el cuadro de segunda oportunidad.','Complete the winners bracket to open the second-chance bracket.'],
    ['Gran final · 1.º y 2.º puesto','Grand final · 1st and 2nd place'],['Final definitiva','Deciding final'],
    ['Ambos equipos tienen una derrota. Este partido decide el título.','Both teams have one defeat. This match decides the title.'],
    ['Si gana el equipo de perdedores, se juega una final definitiva.','If the losers-bracket team wins, a deciding final is played.'],
    ['Completa ambas fases para abrir la final.','Complete both brackets to open the final.'],
    ['El perdedor del último partido de la fase de perdedores obtiene el tercer puesto.','The loser of the last losers-bracket match finishes third.'],
    ['Resultado guardado. Los cruces se actualizan al salir del campo.','Result saved. The bracket updates when you leave the field.'],
    ['Resultado guardado. La clasificación se actualiza automáticamente.','Result saved. The standings update automatically.'],
    ['Introduce los puntos de ambos equipos, sin empates.','Enter both teams’ points. Draws are not allowed.'],
    ['Volver a crear los grupos borrará los resultados de este torneo. Los nombres se conservarán. ¿Continuar?','Recreating the pools will clear this tournament’s results. Names will be kept. Continue?'],
    ['¿Empezar un torneo nuevo? Se borrarán los resultados. Los nombres de los equipos se conservarán.','Start a new tournament? Results will be cleared. Team names will be kept.'],
    ['Torneo reiniciado. Define los equipos para empezar.','Tournament reset. Set up the teams to get started.'],['Progreso recuperado. Puedes continuar donde lo dejaste.','Progress restored. Continue where you left off.'],
    ['Cantidad preparada. Vuelve a crear los grupos para aplicar el cambio.','Team count updated. Recreate the pools to apply the change.'],['Lista actualizada. Escribe los nombres y crea los grupos.','List updated. Enter the names and create pools.'],
    ['Formato preparado. Vuelve a crear los grupos para aplicar el cambio.','Format updated. Recreate the pools to apply the change.'],['Formato elegido. Escribe los equipos y crea los grupos.','Format selected. Enter the teams and create pools.'],
    ['Cambio de lado pendiente','Switch of ends pending'],['Total jugado','Total played'],['Objetivo del set','Set target'],['Cambio pendiente','Switch pending'],['Próximo cambio','Next switch'],['Set terminado','Set finished'],
    ['El historial aparecerá cuando empiece el partido.','The history will appear when the match starts.'],
    ['¿Reiniciar este set a 0–0? Los nombres y el tipo de set se conservarán.','Reset this set to 0–0? Names and the set type will be kept.'],
    ['Cambiar el tipo de set reiniciará el marcador a 0–0. ¿Continuar?','Changing the set type will reset the score to 0–0. Continue?']
  ]);
  const draftNotice='Tienes cambios sin aplicar: los grupos actuales conservan sus equipos y su formato. Vuelve a crearlos para aplicar los cambios.';
  [
    'Los cuatro mejores pasan a dos semifinales, final y partido por el bronce.',
    'Los dos primeros de cada grupo van a oro; el resto, a plata. Los cuatro mejores de cada categoría juegan su podio.',
    'Todos pasan a la fase final. Dos derrotas eliminan; la gran final se repite si es la primera derrota del ganador de la llave principal.',
    'Los dos primeros de cada grupo van a oro; el resto, a plata. Cada categoría disputa su cuadro de doble eliminación.'
  ].forEach(hint=>exact[hint+' '+draftNotice]=exact[hint]+' '+exact[draftNotice]);
  // These patterns translate generated messages while leaving user-entered names untouched.
  const patterns=[
    [/^Paso (\d+)$/, 'Step $1'],
    [/^Equipo (\d+)$/, 'Team $1'],
    [/^Grupo ([A-Z])$/, 'Pool $1'],
    [/^Ganadores R(\d+)$/, 'Winners · round $1'],
    [/^Perdedores R(\d+)$/, 'Losers · round $1'],
    [/^Semifinal (\d+)$/, 'Semifinal $1'],
    [/^(\d+) equipos$/, '$1 teams'],
    [/^(\d+) formatos?$/, (_,n)=>n+' '+(n==='1'?'format':'formats')],
    [/^Desde (\d+) equipos · (.+)$/, (_,n,purpose)=>'From '+n+' teams · '+(exact[purpose]||purpose)],
    [/^Podio de (.+)$/, (_,name)=>'Podium for '+(exact[name]||name)],
    [/^Podio · (.+)$/, (_,name)=>'Podium · '+(exact[name]||name)],
    [/^Puntos de (.+)$/, 'Points for $1'],
    [/^Restar punto al equipo (\d+)$/, 'Subtract a point from team $1'],
    [/^Sumar punto al equipo (\d+)$/, 'Add a point to team $1'],
    [/^Restar punto a (.+)$/, 'Subtract a point from $1'],
    [/^Sumar punto a (.+)$/, 'Add a point to $1'],
    [/^Campeones: (.+)\.$/, 'Champions: $1.'],
    [/^(\d+) equipos repartidos en (\d+) grupo\(s\)\.$/, '$1 teams placed in $2 pool(s).'],
    [/^Grupos: (\d+) de (\d+) partidos completados\./, 'Pools: $1 of $2 matches completed.'],
    [/ Fase final disponible abajo\.$/, ' The final stage is available below.'],
    [/ Ya puedes crear la fase final\.$/, ' You can now create the final stage.'],
    [/ Anota los dos marcadores de cada partido\.$/, ' Enter both scores for every match.'],
    [/ Tienes cambios sin aplicar: los grupos actuales conservan sus equipos y su formato\. Vuelve a crearlos para aplicar los cambios\.$/, ' You have unapplied changes: the current pools keep their teams and format. Recreate them to apply your changes.'],
    [/^Clasifican los (\d+) primeros de esta categoría, según la clasificación de grupos\./, 'The top $1 in this category qualify, based on the pool standings.'],
    [/ El primer clasificado pasa directamente a la final; el perdedor de la semifinal es tercero\.$/, ' The top seed advances directly to the final; the semifinal loser finishes third.'],
    [/^Clasificación de (.+)\. J: jugados; V: victorias; Dif\.: diferencia de puntos; PF: puntos a favor\.$/, (_,name)=>'Standings for '+name.replace(/^Grupo /,'Pool ')+'. P: played; W: wins; Diff.: point difference; PF: points scored.'],
    [/^Set para (.+)$/, 'Set won by $1'],
    [/^(\d+)–(\d+)\. Reinicia el marcador para el siguiente set\.$/, '$1–$2. Reset the scoreboard for the next set.'],
    [/^Corresponde al punto total (\d+)\. Confírmalo cuando cambiéis de campo\.$/, 'Due at a combined total of $1 points. Confirm after switching ends.'],
    [/^Próximo cambio de lado en el punto total (\d+)\.$/, 'Next switch of ends at a combined total of $1 points.'],
    [/^(\d+) puntos$/, '$1 points'],
    [/^(\d+) · ventaja de 2$/, '$1 · win by 2'],
    [/^(.+) suma punto\. Marcador (\d+)-(\d+)\.$/, '$1 scores a point. Score $2–$3.'],
    [/^(.+) resta punto\. Marcador (\d+)-(\d+)\.$/, '$1 loses a point. Score $2–$3.'],
    [/^Aviso de cambio de lado en el punto total (\d+)\.$/, 'Switch-of-ends reminder at a combined total of $1 points.'],
    [/^Cambio de lado del punto (\d+) confirmado\.$/, 'Switch of ends at point $1 confirmed.']
  ];
  window.VolleyI18nPacks=window.VolleyI18nPacks||[];
  window.VolleyI18nPacks.push({exact,patterns});
})();
