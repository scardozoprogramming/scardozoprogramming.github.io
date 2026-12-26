/* Interface and persistence for the fixed-rotation modality. No existing session keys are changed. */
(() => {
  'use strict';
  const C = window.FixedRotation,
    host = document.getElementById('rf-app'),
    status = document.getElementById('rf-status');
  const STORE = 'volleyplaya.fixed-rotation.v1',
    ARCHIVE = 'volleyplaya.fixed-rotation.history.v1';
  const esc = (v) =>
    String(v ?? '').replace(
      /[&<>"']/g,
      (x) =>
        ({
          '&': '&amp;',
          '<': '&lt;',
          '>': '&gt;',
          '"': '&quot;',
          "'": '&#39;',
        })[x],
    );
  let s = C.fresh(),
    saved = true,
    viewRound = 1,
    rankFilter = 'all',
    matrixMode = 'partners',
    compatFilter = 'all',
    inspectId = 0,
    editRound = 0,
    archive = [],
    message = '',
    playerQuery = '',
    courtQuery = '',
    setEdit = '',
    projection = false,
    noticeTimer = null,
    recoveryRaw = '';
  try {
    const raw = localStorage.getItem(STORE);
    if (raw) s = C.restore(JSON.parse(raw));
    const list = JSON.parse(localStorage.getItem(ARCHIVE) || '[]');
    if (Array.isArray(list))
      archive = list.filter((x) => x?.schema === C.SCHEMA);
  } catch (e) {
    try {
      const raw = localStorage.getItem(STORE);
      if (raw) {
        recoveryRaw = raw;
        localStorage.setItem(STORE + '.recovery.' + Date.now(), raw);
      }
    } catch (_) {}
    saved = false;
    message =
      'No se pudo recuperar una copia local. Importa una copia JSON o inicia un torneo nuevo.';
  }
  const activeRound = () =>
    s.rounds.find((r) => ['live', 'paused'].includes(r.status));
  const nextRound = () => s.rounds.find((r) => r.status === 'pending');
  viewRound = (activeRound() || nextRound() || s.rounds.at(-1))?.number || 1;
  const person = (id) => s.players.find((p) => p.id === Number(id));
  const name = (id) => {
    const p = person(id);
    return p
      ? p.name +
          (p.nickname ? ' · ' + p.nickname : '') +
          (s.players.filter(
            (q) => q.name === p.name && q.nickname === p.nickname,
          ).length > 1
            ? ' (#' + p.id + ')'
            : '')
      : '#' + id;
  };
  const court = (id) =>
    s.courts.find((c) => c.id === Number(id))?.name || 'Pista ' + id;
  const genders = { f: 'Femenino', m: 'Masculino', '?': 'Pendiente' };
  const states = {
    present: 'Disponible',
    absent: 'Ausencia temporal',
    withdrawn: 'Retirado',
    reserve: 'Reserva',
  };
  const roundsLabels = {
    pending: 'Pendiente',
    live: 'En juego',
    paused: 'Pausada',
    done: 'Finalizada',
    skipped: 'Sin resultado',
  };
  const formats = {
    time: 'Por tiempo',
    15: 'A 15 puntos',
    21: 'A 21 puntos',
    custom: 'Puntos personalizados',
    sets: 'Mejor de tres sets',
  };
  const tieLabels = {
    winrate: '% victorias → diferencia media → victorias → puntos',
    avg: 'Diferencia media → % victorias → victorias → puntos',
    points: 'Puntos a favor → diferencia → victorias',
    wins: 'Victorias → diferencia → puntos',
  };
  const dt = (x) =>
    x
      ? new Date(x).toLocaleString('es-ES', {
          dateStyle: 'short',
          timeStyle: 'short',
        })
      : '—';
  const pct = (x) => (x * 100).toFixed(1) + '%';
  const fmt = (x) => Number(x).toFixed(2);
  const safeFile = () =>
    s.name.replace(/[^\p{L}\p{N}_.-]+/gu, '_').slice(0, 70) || 'Americano';
  const opts = (obj, val) =>
    Object.entries(obj)
      .map(
        ([v, n]) =>
          '<option value="' +
          esc(v) +
          '" ' +
          (String(v) === String(val) ? 'selected' : '') +
          '>' +
          esc(n) +
          '</option>',
      )
      .join('');
  const btn = (action, label, cls = 'secondary', attr = '') =>
    '<button type="button" class="rf-btn ' +
    cls +
    '" data-action="' +
    action +
    '" ' +
    attr +
    '>' +
    esc(label) +
    '</button>';
  const field = (label, html, wide = '') =>
    '<label class="' + wide + '">' + esc(label) + html + '</label>';
  const input = (field, value, type = 'text', extra = '') =>
    '<input data-config="' +
    field +
    '" type="' +
    type +
    '" value="' +
    esc(value) +
    '" ' +
    extra +
    '>';
  const select = (key, obj, val) =>
    '<select data-config="' + key + '">' + opts(obj, val) + '</select>';
  const check = (key, label, val) =>
    '<label class="rf-check"><input type="checkbox" data-config="' +
    key +
    '" ' +
    (val ? 'checked' : '') +
    '>' +
    esc(label) +
    '</label>';
  const role = (p) => (p?.group === s.fixedGroup ? 'Fijo' : 'Rotativo');
  const roleBadge = (g, fg = s.fixedGroup) =>
    '<span class="rf-role ' +
    (g === fg ? 'rf-fixed' : 'rf-rot') +
    '">Grupo ' +
    esc(g) +
    ' · ' +
    (g === fg ? 'Fijo' : 'Rotativo') +
    '</span>';
  const metric = (x, label) =>
    '<div class="rf-metric"><strong>' +
    esc(x) +
    '</strong><span class="rf-small">' +
    esc(label) +
    '</span></div>';
  const table = (heads, rows, cls = '') =>
    '<div class="rf-tablewrap" tabindex="0" role="region" aria-label="Tabla de datos"><table class="rf-table ' +
    cls +
    '"><thead><tr>' +
    heads.map((h) => '<th scope="col">' + esc(h) + '</th>').join('') +
    '</tr></thead><tbody>' +
    rows
      .map(
        (r) => '<tr>' + r.map((v) => '<td>' + v + '</td>').join('') + '</tr>',
      )
      .join('') +
    '</tbody></table></div>';
  const notify = (msg) => {
    message = msg;
    status.textContent = msg;
    clearTimeout(noticeTimer);
    noticeTimer = setTimeout(() => {
      if (message === msg) {
        message = '';
        status.textContent = '';
      }
    }, 9000);
  };
  function save() {
    try {
      localStorage.setItem(STORE, JSON.stringify(C.backup(s)));
      saved = true;
      if (s.phase === 'finished') archiveCurrent();
    } catch (e) {
      saved = false;
      notify('No se pudo guardar automáticamente. Descarga una copia JSON.');
    }
  }
  function archiveCurrent() {
    if (!s.players.length && !s.rounds.length) return;
    try {
      archive = [C.backup(s), ...archive.filter((x) => x.data.id !== s.id)];
      localStorage.setItem(ARCHIVE, JSON.stringify(archive));
    } catch (e) {
      notify('No se pudo guardar en el historial; exporta una copia JSON.');
    }
  }
  function download(content, extension, type) {
    const b = new Blob([content], { type }),
      a = document.createElement('a'),
      url = URL.createObjectURL(b);
    a.href = url;
    a.download = safeFile() + '.' + extension;
    document.body.append(a);
    a.click();
    a.remove();
    setTimeout(() => URL.revokeObjectURL(url), 2000);
  }
  function clipboard(t) {
    if (navigator.clipboard?.writeText)
      navigator.clipboard
        .writeText(t)
        .then(() => notify('Texto copiado. Pégalo en WhatsApp.'))
        .catch(() => showCopy(t));
    else showCopy(t);
  }
  function showCopy(t) {
    const d = document.createElement('dialog');
    d.innerHTML =
      '<h2>Texto para compartir</h2><label>Selecciona y copia<textarea rows="9">' +
      esc(t) +
      '</textarea></label><div class="rf-actions"><button class="rf-btn secondary" type="button">Cerrar</button></div>';
    document.body.append(d);
    d.querySelector('button').onclick = () => d.close();
    d.addEventListener('close', () => d.remove());
    d.showModal();
    d.querySelector('textarea').select();
  }
  function setupWarn() {
    const pool = s.players.filter(
        (p) => !['reserve', 'withdrawn'].includes(p.status),
      ),
      women = pool.filter((p) => p.gender === 'f').length,
      pending = pool.filter((p) => p.gender === '?').length;
    const warnings = [];
    if (pool.length % 2) warnings.push('Número impar: ' + pool.length + '.');
    if (pending)
      warnings.push(pending + ' participante(s) con género pendiente.');
    if (women > Math.ceil(pool.length / 2))
      warnings.push(
        'Las mujeres superan la capacidad del grupo A equilibrado.',
      );
    if (pool.length % 4)
      warnings.push(
        'No todos podrán jugar simultáneamente aunque sobren pistas.',
      );
    return warnings.length
      ? '<div class="rf-alert"><strong>Revisa la configuración.</strong> ' +
          esc(warnings.join(' ')) +
          ' Puedes confirmar género, marcar como reserva o autorizar una excepción.</div>'
      : '';
  }
  function setupPanel() {
    return (
      '<section class="rf-card"><h2>Configura tu torneo</h2><div class="rf-fields">' +
      field(
        'Nombre del torneo',
        input('name', s.name, 'text', 'maxlength="120"'),
        'wide',
      ) +
      field(
        'Fecha y hora previstas',
        input('start', s.start, 'datetime-local'),
      ) +
      field(
        'Duración de partido (min)',
        input('duration', s.duration, 'number', 'min="1" max="180"'),
      ) +
      field(
        'Transición entre partidos (min)',
        input('transition', s.transition, 'number', 'min="0" max="60"'),
      ) +
      field(
        'Número de rondas',
        input('roundCount', s.roundCount, 'number', 'min="1" max="1000"'),
      ) +
      field('Puntuación', select('scoring', formats, s.scoring)) +
      (s.scoring === 'custom'
        ? field(
            'Puntos objetivo',
            input('target', s.target, 'number', 'min="1" max="999"'),
          )
        : '') +
      field('Desempates', select('tie', tieLabels, s.tie), 'wide') +
      '</div>' +
      (s.scoring !== 'time'
        ? check('winByTwo', 'Exigir diferencia de dos puntos', s.winByTwo)
        : '') +
      '<p class="rf-small">' +
      (s.scoring === 'sets'
        ? 'Sets 1 y 2 a 21 puntos, tercer set a 15. La diferencia de puntos se puede configurar.'
        : s.scoring === 'time'
          ? 'Se aceptan empates. El resultado al finalizar el tiempo se asigna a ambos integrantes.'
          : 'Gana quien alcanza el objetivo con la diferencia configurada.') +
      '</p><div class="rf-actions">' +
      btn('next', 'Continuar a participantes', '') +
      btn('demo', 'Cargar caso de prueba de 24') +
      '</div></section>'
    );
  }
  function playerRows(live) {
    const filtered = s.players.filter(
      (p) =>
        !playerQuery ||
        [p.name, p.nickname, p.id]
          .join(' ')
          .toLowerCase()
          .includes(playerQuery.toLowerCase()),
    );
    return filtered.map((p) => {
      const base = ' data-player="' + p.id + '" ';
      return [
        '<input aria-label="Nombre #' +
          p.id +
          '"' +
          base +
          'data-field="name" maxlength="150" value="' +
          esc(p.name) +
          '">',
        '<input aria-label="Apodo #' +
          p.id +
          '"' +
          base +
          'data-field="nickname" maxlength="150" value="' +
          esc(p.nickname) +
          '">',
        '<select aria-label="Género #' +
          p.id +
          '"' +
          base +
          'data-field="gender">' +
          opts(genders, p.gender) +
          '</select>',
        '<select aria-label="Nivel #' +
          p.id +
          '"' +
          base +
          'data-field="level">' +
          opts(
            {
              0: 'Sin nivel',
              1: '1 · Inicial',
              2: '2',
              3: '3 · Intermedio',
              4: '4',
              5: '5 · Avanzado',
            },
            p.level,
          ) +
          '</select>',
        '<select aria-label="Asistencia #' +
          p.id +
          '"' +
          base +
          'data-field="status">' +
          opts(states, p.status) +
          '</select>',
        '<input aria-label="Hora prevista #' +
          p.id +
          '"' +
          base +
          'type="time" data-field="arrival" value="' +
          esc(p.arrival) +
          '">',
        '<select aria-label="Grupo #' +
          p.id +
          '"' +
          base +
          'data-field="group">' +
          opts({ '': 'Por asignar', A: 'A', B: 'B' }, p.group) +
          '</select>',
        live
          ? '<span class="rf-small">' +
            (p.group ? esc(role(p)) : 'Sin grupo') +
            '</span>'
          : '<input type="checkbox" aria-label="Bloquear grupo #' +
            p.id +
            '"' +
            base +
            'data-field="locked" ' +
            (p.locked ? 'checked' : '') +
            '>',
        btn(
          live ? 'withdraw' : 'delete-player',
          live ? 'Retirar' : 'Eliminar',
          'danger',
          'data-id="' + p.id + '"',
        ),
      ];
    });
  }
  function playersPanel(live = false) {
    if (s.phase === 'finished')
      return (
        '<section class="rf-card"><h2>Participantes del torneo finalizado</h2>' +
        table(
          ['ID', 'Nombre', 'Grupo', 'Género', 'Nivel', 'Estado'],
          s.players.map((p) => [
            p.id,
            esc(name(p.id)),
            esc(p.group),
            esc(genders[p.gender]),
            p.level,
            esc(states[p.status]),
          ]),
        ) +
        '</section>'
      );
    const groupA = s.players.filter(
        (p) => C.available(p) && p.group === 'A',
      ).length,
      groupB = s.players.filter(
        (p) => C.available(p) && p.group === 'B',
      ).length;
    const present = s.players.filter(C.available).length;
    return (
      '<section class="rf-card"><h2>Participantes <span class="rf-small">(' +
      present +
      ' disponibles / ' +
      s.players.length +
      ' registrados)</span></h2>' +
      (!live
        ? setupWarn()
        : '<p class="rf-small">Los cambios de asistencia se aplican a las próximas rondas. Si alguien está jugando, completa esa ronda o autoriza omitir su resultado. Las horas de llegada son informativas; marca disponible al llegar.</p>') +
      (live && groupA !== groupB
        ? '<div class="rf-alert">Asistencia desigual: A ' +
          groupA +
          ' · B ' +
          groupB +
          '. Se adaptan descansos y parejas; revisa la equidad antes de iniciar la siguiente ronda.</div>'
        : '') +
      '<form id="rf-add-player" class="rf-fields">' +
      field(
        'Nombre',
        '<input name="name" required maxlength="150" autocomplete="off">',
      ) +
      field(
        'Género',
        '<select name="gender">' + opts(genders, '?') + '</select>',
      ) +
      field(
        'Grupo',
        '<select name="group">' +
          opts({ '': 'Por asignar', A: 'A', B: 'B' }, '') +
          '</select>',
      ) +
      '<button class="rf-btn" type="submit">Añadir participante</button></form><details class="rf-guide"><summary>Importar listado de participantes</summary><div><p class="rf-small">Una persona por línea: nombre;género (f/m/?);nivel (1–5);grupo (A/B). También puedes importar CSV o TXT con UTF-8 y separador punto y coma. No deduplicamos por nombre.</p><label>Listado<textarea id="rf-import-text" rows="5" placeholder="Anto;f;3;A&#10;Santi;m;4;B"></textarea></label><div class="rf-actions">' +
      btn('import-text', 'Importar listado') +
      '<label>Archivo CSV/TXT<input type="file" id="rf-import-file" accept=".csv,.txt,text/csv,text/plain"></label></div></div></details><div class="rf-inline">' +
      field(
        'Buscar participante',
        '<input id="rf-player-search" value="' +
          esc(playerQuery) +
          '" placeholder="Nombre o ID">',
      ) +
      '</div>' +
      table(
        [
          'Nombre',
          'Apellido/apodo',
          'Género',
          'Nivel',
          'Asistencia',
          'Llegada prevista',
          'Grupo',
          live ? 'Rol' : 'Bloquear',
          'Acción',
        ],
        playerRows(live),
      ) +
      '<div class="rf-actions">' +
      (live
        ? btn('regenerate', 'Recalcular rondas pendientes', '')
        : btn('back', 'Atrás') + btn('next', 'Continuar a pistas', '')) +
      '</div></section>'
    );
  }
  function courtsPanel(live = false) {
    if (s.phase === 'finished')
      return (
        '<section class="rf-card"><h2>Pistas del torneo finalizado</h2>' +
        table(
          ['ID', 'Nombre', 'Estado'],
          s.courts.map((c) => [
            c.id,
            esc(c.name),
            c.active ? 'Activa' : 'Retirada',
          ]),
        ) +
        '</section>'
      );
    return (
      '<section class="rf-card"><h2>Pistas disponibles</h2><p class="rf-small">Puedes crear las pistas que necesites. Si hay menos de cuatro jugadores por pista, quedarán libres. Una pista retirada durante una ronda no se reutilizará en las siguientes.</p><form id="rf-add-courts" class="rf-fields">' +
      field(
        'Añadir cantidad',
        '<input name="count" type="number" value="1" min="1" max="500" required>',
      ) +
      '<button type="submit" class="rf-btn">Añadir pistas</button></form>' +
      table(
        ['Pista', 'Nombre', 'Disponibilidad'],
        s.courts.map((c) => [
          esc(c.id),
          '<input aria-label="Nombre pista ' +
            c.id +
            '" data-court="' +
            c.id +
            '" data-field="name" maxlength="100" value="' +
            esc(c.name) +
            '">',
          '<label class="rf-check"><input type="checkbox" aria-label="Pista ' +
            c.id +
            ' disponible" data-court="' +
            c.id +
            '" data-field="active" ' +
            (c.active ? 'checked' : '') +
            '> Disponible</label>',
        ]),
      ) +
      '<div class="rf-actions">' +
      (live
        ? btn('regenerate', 'Recalcular pendientes', '')
        : btn('back', 'Atrás') + btn('next', 'Continuar al sorteo', '')) +
      '</div></section>'
    );
  }
  function drawPanel() {
    const d = s.draw;
    return (
      '<section class="rf-card"><h2>Sorteo y asignación</h2><p>El grupo A contiene las mujeres y los hombres necesarios. El sorteo usa una semilla reproducible de 32 bits; puedes repetirlo antes de confirmar. Los jugadores bloqueados conservan su grupo.</p>' +
      setupWarn() +
      '<div class="rf-fields">' +
      field(
        'Grupo que permanece fijo',
        select(
          'fixedGroup',
          { A: 'A · Fijos (por defecto)', B: 'B · Fijos (invertir roles)' },
          s.fixedGroup,
        ),
      ) +
      field(
        'Semilla (opcional)',
        '<input id="rf-seed" type="number" min="0" max="4294967295" placeholder="Automática">',
      ) +
      '</div>' +
      check(
        'balanced',
        'Equilibrar distribución inicial por nivel',
        s.balanced,
      ) +
      check(
        'allowExceptions',
        'Autorizo una división excepcional si las reglas normales no son posibles',
        s.allowExceptions,
      ) +
      '<div class="rf-actions">' +
      btn('draw', d ? 'Repetir sorteo' : 'Realizar sorteo', '') +
      btn('manual', 'Asignación manual') +
      '</div>' +
      (d
        ? '<div class="rf-ok">Semilla: <strong>' +
          esc(d.seed ?? 'Manual') +
          '</strong> · ' +
          dt(d.time) +
          ' · ' +
          (d.confirmed ? 'Confirmado' : 'Pendiente de confirmación') +
          '</div><div class="rf-cols">' +
          ['A', 'B']
            .map(
              (g) =>
                '<div><h3>' +
                roleBadge(g) +
                ' · ' +
                s.players.filter(
                  (p) =>
                    p.group === g &&
                    !['withdrawn', 'reserve'].includes(p.status),
                ).length +
                '</h3><ul class="rf-list">' +
                s.players
                  .filter(
                    (p) =>
                      p.group === g &&
                      !['withdrawn', 'reserve'].includes(p.status),
                  )
                  .map(
                    (p) =>
                      '<li><span>' +
                      esc(name(p.id)) +
                      ' <small class="rf-small">' +
                      esc(genders[p.gender]) +
                      '</small></span><select data-player="' +
                      p.id +
                      '" data-field="group" aria-label="Mover a ' +
                      esc(name(p.id)) +
                      '">' +
                      opts({ A: 'Grupo A', B: 'Grupo B' }, p.group) +
                      '</select></li>',
                  )
                  .join('') +
                '</ul></div>',
            )
            .join('') +
          '</div><p class="rf-small">Orden de pistas sorteado: ' +
          esc(d.courts.map(court).join(' → ')) +
          '</p>'
        : '') +
      '<div class="rf-actions">' +
      btn('back', 'Atrás') +
      btn(
        'confirm-draw',
        'Confirmar grupos y generar rondas',
        '',
        ' ' + (!d ? 'disabled' : ''),
      ) +
      '</div></section>'
    );
  }
  function summaryMetrics() {
    const total = s.rounds.reduce((n, r) => n + r.matches.length, 0),
      done = s.rounds.filter((r) => r.status === 'done').length,
      finished = s.rounds
        .flatMap((r) => r.matches)
        .filter((m) => m.status === 'done').length;
    return (
      '<div class="rf-metrics">' +
      metric(s.players.filter(C.available).length, 'Disponibles') +
      metric(s.courts.filter((c) => c.active).length, 'Pistas disponibles') +
      metric(done + ' / ' + s.roundCount, 'Rondas cerradas') +
      metric(finished + ' / ' + total, 'Resultados registrados') +
      '</div><progress class="rf-progress" aria-label="Progreso de rondas" max="' +
      Math.max(1, s.roundCount) +
      '" value="' +
      done +
      '"></progress>'
    );
  }
  function quality() {
    if (!s.rounds.length) return '';
    const h = C.history(s, s.rounds, true).map;
    const v = [...h.values()].filter((p) => p.played || p.rests);
    const played = v.map((p) => p.played),
      rests = v.map((p) => p.rests);
    const repeated = s.rounds.reduce((n, r) => n + r.repeats, 0);
    return (
      '<div class="rf-metrics">' +
      metric(
        s.rounds.reduce((n, r) => n + r.matches.length, 0),
        'Partidos del calendario',
      ) +
      metric(repeated, 'Parejas repetidas previstas') +
      metric(
        v.length ? Math.min(...played) + '–' + Math.max(...played) : '—',
        'Partidos por persona',
      ) +
      metric(
        v.length ? Math.min(...rests) + '–' + Math.max(...rests) : '—',
        'Descansos por persona',
      ) +
      '</div>'
    );
  }
  function playerTile(id, fg, ids) {
    const p = person(id),
      fixed = ids.includes(id);
    return (
      '<div class="rf-person ' +
      (fixed ? 'rf-fixed' : 'rf-rot') +
      '">' +
      esc(name(id)) +
      '<small>' +
      esc(fixed ? 'Fijo' : 'Rotativo') +
      ' · G' +
      esc(fixed ? fg : fg === 'A' ? 'B' : 'A') +
      '</small></div>'
    );
  }
  function dest(id, r) {
    const next = s.rounds.find((x) => x.number === r.number + 1);
    if (!next) return 'Fin del calendario';
    const m = next.matches.find((x) => [...x.a, ...x.b].includes(id));
    return m
      ? court(m.court)
      : next.rest.includes(id)
        ? 'Descanso'
        : 'No disponible';
  }
  function matchCard(r, m) {
    const active =
        ['live', 'paused', 'done'].includes(r.status) && m.status !== 'skipped',
      res = m.result,
      editing = setEdit === m.id || !res;
    const sets = res?.sets || [];
    const labels = s.scoring === 'sets' ? [1, 2, 3] : [1];
    return (
      '<article class="rf-court"><header class="rf-court-head"><h3>' +
      esc(court(m.court)) +
      '</h3><span class="rf-small">' +
      esc(roundsLabels[m.status]) +
      (m.status === 'live'
        ? '<span class="rf-card-clock"> · --:--</span>'
        : '') +
      '</span></header><div class="rf-sand"><div class="rf-team"><span class="rf-team-title">Pareja 1</span>' +
      m.a.map((id) => playerTile(id, r.fixedGroup, m.fixed)).join('') +
      '</div><div class="rf-team"><span class="rf-team-title">Pareja 2</span>' +
      m.b.map((id) => playerTile(id, r.fixedGroup, m.fixed)).join('') +
      '</div></div><div class="rf-court-bottom">' +
      (res
        ? '<div class="rf-scoreline">' +
          res.pfA +
          ' – ' +
          res.pfB +
          '</div><p><strong>' +
          esc(
            res.winner === 'draw'
              ? 'Empate'
              : 'Ganador: pareja ' + (res.winner === 'a' ? '1' : '2'),
          ) +
          '</strong>' +
          (s.scoring === 'sets'
            ? ' · ' + esc(res.sets.map((a) => a.join('–')).join(' / '))
            : '') +
          '</p>'
        : '') +
      '<p class="rf-small">Rotativos → ' +
      [...m.a, ...m.b]
        .filter((id) => !m.fixed.includes(id))
        .map((id) => esc(name(id) + ' → ' + dest(id, r)))
        .join(' · ') +
      '</p>' +
      (m.start
        ? '<p class="rf-small">Inicio: ' +
          esc(dt(m.start)) +
          ' · Fin: ' +
          esc(dt(m.end)) +
          '</p>'
        : '') +
      (active && editing
        ? '<form class="rf-scoreform" data-score="' +
          esc(m.id) +
          '" data-round="' +
          r.number +
          '">' +
          labels
            .map(
              (n, i) =>
                field(
                  (labels.length > 1 ? 'Set ' + n + ' · ' : '') + 'Pareja 1',
                  '<input name="a' +
                    i +
                    '" type="number" min="0" max="999" ' +
                    ((i < 2 && labels.length > 1) || i === 0
                      ? 'required'
                      : '') +
                    ' value="' +
                    esc(sets[i]?.[0] ?? '') +
                    '">',
                ) +
                field(
                  (labels.length > 1 ? 'Set ' + n + ' · ' : '') + 'Pareja 2',
                  '<input name="b' +
                    i +
                    '" type="number" min="0" max="999" ' +
                    ((i < 2 && labels.length > 1) || i === 0
                      ? 'required'
                      : '') +
                    ' value="' +
                    esc(sets[i]?.[1] ?? '') +
                    '">',
                ),
            )
            .join('') +
          '<button class="rf-btn" type="submit">Guardar resultado</button></form>'
        : active
          ? btn(
              'edit-score',
              'Corregir resultado',
              'secondary',
              'data-id="' + esc(m.id) + '"',
            )
          : '') +
      '</div></article>'
    );
  }
  function assignments(r) {
    if (editRound !== r.number || r.status !== 'pending') return '';
    return (
      '<form id="rf-assign" data-round="' +
      r.number +
      '" class="rf-card"><h3>Corregir distribución de la ronda ' +
      r.number +
      '</h3><p class="rf-small">Cada pista conserva dos participantes de cada grupo. Al guardar, se recalcula el calendario posterior. Se aplica una excepción manual a la rotación fija.</p>' +
      table(
        [
          'Pista',
          'Pareja 1 fijo',
          'Pareja 1 rotativo',
          'Pareja 2 fijo',
          'Pareja 2 rotativo',
        ],
        r.matches.map((m, i) => [
          esc(court(m.court)),
          ...[...m.a, ...m.b].map(
            (id, j) =>
              '<select aria-label="Asignación ' +
              esc(court(m.court)) +
              ' ' +
              (j + 1) +
              '" name="p' +
              i +
              '_' +
              j +
              '">' +
              opts(
                Object.fromEntries(
                  r.eligible
                    .filter(
                      (x) =>
                        person(x)?.group ===
                        (j % 2
                          ? r.fixedGroup === 'A'
                            ? 'B'
                            : 'A'
                          : r.fixedGroup),
                    )
                    .map((x) => [x, name(x)]),
                ),
                id,
              ) +
              '</select>',
          ),
        ]),
      ) +
      '<button class="rf-btn" type="submit">Guardar asignaciones</button></form>'
    );
  }
  function roundsPanel(preview = false) {
    if (!s.rounds.length)
      return (
        '<section class="rf-card"><h2>Sin calendario</h2><p>Registra jugadores disponibles de ambos grupos y activa una pista.</p>' +
        btn('regenerate', 'Generar rondas', '') +
        '</section>'
      );
    const r = s.rounds.find((x) => x.number === viewRound) || s.rounds[0],
      live = activeRound(),
      next = nextRound(),
      done = s.rounds.filter((x) => x.status === 'done'),
      prev = done.at(-1),
      started = s.startedAt;
    const actual = C.history(s).map,
      eligible = s.players.filter(
        (p) => p.status === 'present' || actual.get(p.id)?.played > 0,
      ),
      missing = eligible.filter((p) => !actual.get(p.id)?.played);
    return (
      (preview ? quality() : summaryMetrics()) +
      (started && !missing.length && eligible.length
        ? '<div class="rf-ok" role="status">Primera vuelta completada: todos los participantes disponibles han jugado al menos un partido. Ya puedes consultar la clasificación.</div>'
        : '') +
      (live && live.matches.every((m) => m.status === 'done')
        ? '<div class="rf-ok" role="status">Todos los resultados de la ronda ' +
          live.number +
          ' están registrados. Puedes finalizarla.</div>'
        : '') +
      '<section class="rf-card"><div class="rf-round-nav"><div><p class="eyebrow">' +
      (preview ? 'Previsualización' : 'Calendario') +
      '</p><h2>Ronda ' +
      r.number +
      ' de ' +
      s.roundCount +
      '</h2><span class="rf-small">' +
      esc(roundsLabels[r.status]) +
      ' · ' +
      (r.mode === 'strict' ? 'Rotación fija estricta' : 'Rotación adaptada') +
      '</span></div><div class="rf-actions">' +
      btn(
        'round-prev',
        'Anterior',
        'secondary',
        r.number === 1 ? 'disabled' : '',
      ) +
      field(
        'Ir a ronda',
        '<select id="rf-round-select">' +
          opts(
            Object.fromEntries(
              s.rounds.map((x) => [
                x.number,
                'Ronda ' + x.number + ' · ' + roundsLabels[x.status],
              ]),
            ),
            r.number,
          ) +
          '</select>',
      ) +
      btn(
        'round-next',
        'Siguiente',
        'secondary',
        r.number === s.rounds.length ? 'disabled' : '',
      ) +
      '</div></div><div class="rf-map" aria-label="Sentido de rotación">' +
      r.matches
        .map(
          (m) =>
            '<span>' +
            esc(court(m.court)) +
            '</span><b aria-hidden="true">→</b>',
        )
        .join('') +
      '<span>↻ Retorno</span></div><p class="rf-small">Fijos: verde y etiqueta «Fijo». Rotativos: azul y etiqueta «Rotativo». Consulta el próximo destino de cada jugador.</p>' +
      (r.repeats
        ? '<div class="rf-alert">' +
          r.repeats +
          ' parejas ya utilizadas en esta ronda prevista. Las restricciones o la duración del torneo pueden exigir repeticiones.</div>'
        : '') +
      (r.status === 'live' || r.status === 'paused'
        ? '<div class="rf-inline"><span class="rf-clock" id="rf-clock" aria-label="Tiempo restante">--:--</span>' +
          btn('pause', r.status === 'paused' ? 'Reanudar' : 'Pausar') +
          btn('finish-round', 'Finalizar ronda', '') +
          '</div>'
        : '') +
      (!preview && r === next && !live && s.phase !== 'finished'
        ? '<div class="rf-actions">' +
          btn('start-round', 'Iniciar ronda ' + r.number, '') +
          (prev ? '<span class="rf-small" id="rf-transition"></span>' : '') +
          '</div>'
        : '') +
      '<div class="rf-actions">' +
      btn('copy-round', 'Copiar para WhatsApp') +
      (!preview
        ? btn(
            'projection',
            projection ? 'Salir de proyección' : 'Vista de proyección',
          )
        : '') +
      (r.status === 'pending' && s.phase !== 'finished'
        ? btn('edit-assign', 'Corregir asignaciones')
        : '') +
      '</div></section>' +
      assignments(r) +
      '<div class="rf-courts">' +
      r.matches.map((m) => matchCard(r, m)).join('') +
      '</div><section class="rf-card" style="margin-top:16px"><h3>Descansan (' +
      r.rest.length +
      ')</h3>' +
      (r.rest.length
        ? '<div class="rf-pills">' +
          r.rest
            .map(
              (id) =>
                '<span class="rf-role ' +
                (person(id)?.group === r.fixedGroup ? 'rf-fixed' : 'rf-rot') +
                '">' +
                esc(name(id)) +
                '</span>',
            )
            .join('') +
          '</div>'
        : '<p class="rf-small">Nadie descansa en esta ronda.</p>') +
      '</section>' +
      (preview
        ? '<div class="rf-actions">' +
          btn('back', 'Volver al sorteo') +
          btn('begin', 'Confirmar calendario e iniciar competición', '') +
          '</div>'
        : '')
    );
  }
  function rankingPanel() {
    const data = C.rank(s, rankFilter);
    return (
      '<section class="rf-card"><h2>Clasificación individual</h2><div class="rf-fields">' +
      field(
        'Clasificación',
        '<select id="rf-rank-filter">' +
          opts(
            {
              all: 'General',
              A: 'Grupo A',
              B: 'Grupo B',
              f: 'Femenina',
              m: 'Masculina',
            },
            rankFilter,
          ) +
          '</select>',
      ) +
      field('Criterio', select('tie', tieLabels, s.tie), 'wide') +
      '</div><p class="rf-small">Cada jugador recibe los puntos de la pareja. ' +
      esc(tieLabels[s.tie]) +
      '. Sin partidos, sin posición. Un empate exacto comparte posición. </p>' +
      table(
        [
          'Pos.',
          'Jugador',
          'G',
          'PJ',
          'PG',
          'PP',
          'E',
          'PF',
          'PC',
          'Dif.',
          '% vict.',
          'Dif. media',
          'Parejas',
          'Rivales',
          'Desc.',
        ],
        data.map((p) => [
          p.position ?? '—',
          esc(name(p.id)),
          esc(p.group),
          p.played,
          p.wins,
          p.losses,
          p.draws,
          p.pf,
          p.pa,
          p.diff,
          pct(p.winrate),
          fmt(p.avg),
          p.partners.size,
          p.rivals.size,
          p.rests,
        ]),
      ) +
      '</section>'
    );
  }
  function statsPanel() {
    const h = C.history(s);
    const p = person(inspectId) || s.players[0];
    const t = p ? h.map.get(p.id) : null;
    const pairs = [...h.pairs.values()]
      .filter((x) => {
        const a = person(x.a),
          b = person(x.b);
        return (
          compatFilter === 'all' ||
          (compatFilter === 'mixed' &&
            a.gender !== b.gender &&
            a.gender !== '?' &&
            b.gender !== '?') ||
          (compatFilter === 'f' && a.gender === 'f' && b.gender === 'f') ||
          (compatFilter === 'm' && a.gender === 'm' && b.gender === 'm') ||
          (compatFilter === 'samelevel' &&
            a.level > 0 &&
            a.level === b.level) ||
          (compatFilter === 'nearlevel' &&
            a.level > 0 &&
            b.level > 0 &&
            Math.abs(a.level - b.level) <= 1)
        );
      })
      .sort((a, b) => b.n - a.n || a.a - b.a);
    const subset = s.players.slice(0, 100);
    return (
      '<section class="rf-card"><h2>Compatibilidad observada</h2>' +
      field(
        'Filtrar compatibilidad',
        '<select id="rf-compat-filter">' +
          opts(
            {
              all: 'Todas las parejas',
              mixed: 'Mixtas',
              f: 'Femeninas',
              m: 'Masculinas',
              samelevel: 'Mismo nivel',
              nearlevel: 'Niveles próximos (±1)',
            },
            compatFilter,
          ) +
          '</select>',
      ) +
      '<p class="rf-small">Se conserva la fórmula de Americano Open Play: parte de 50 y pondera resultados sobre la expectativa Elo y diferencia media de puntos por n/(n+4), con límite 5–95. No es una probabilidad ni una medición fiable con pocos partidos. Sin partidos juntos no hay índice.</p>' +
      table(
        [
          'Pareja',
          'PJ',
          'Victorias',
          'Dif. media',
          'Índice / 100',
          'Confianza',
        ],
        pairs.map((x) => [
          esc(name(x.a) + ' + ' + name(x.b)),
          x.n,
          x.wins,
          fmt((x.for - x.against) / x.n),
          C.compat(x) ?? '—',
          x.n >= 6 ? 'Alta' : x.n >= 3 ? 'Media' : 'Baja',
        ]),
      ) +
      '</section><section class="rf-card"><h2>Historial individual</h2>' +
      field(
        'Participante',
        '<select id="rf-inspect">' +
          opts(
            Object.fromEntries(s.players.map((p) => [p.id, name(p.id)])),
            p?.id,
          ) +
          '</select>',
      ) +
      (t
        ? '<div class="rf-metrics">' +
          metric(t.played, 'Partidos') +
          metric(t.rests, 'Descansos') +
          metric(t.partners.size, 'Compañeros distintos') +
          metric(t.rivals.size, 'Rivales distintos') +
          '</div>' +
          table(
            ['Ronda', 'Pista', 'Compañero', 'Rivales', 'Resultado'],
            s.rounds.flatMap((r) =>
              r.matches
                .filter(
                  (m) => m.status === 'done' && [...m.a, ...m.b].includes(p.id),
                )
                .map((m) => {
                  const own = m.a.includes(p.id) ? m.a : m.b,
                    opp = own === m.a ? m.b : m.a;
                  return [
                    r.number,
                    esc(court(m.court)),
                    esc(name(own.find((x) => x !== p.id))),
                    esc(opp.map(name).join(' + ')),
                    esc(m.result.pfA + '–' + m.result.pfB),
                  ];
                }),
            ),
          )
        : '') +
      '</section><section class="rf-card"><h2>Matriz de encuentros</h2>' +
      field(
        'Tipo de relación',
        '<select id="rf-matrix">' +
          opts({ partners: 'Compañeros', rivals: 'Rivales' }, matrixMode) +
          '</select>',
      ) +
      (s.players.length > 100
        ? '<p class="rf-small">Vista limitada a 100 personas por rendimiento; el Excel incluye todas las relaciones.</p>'
        : '') +
      '<div class="rf-tablewrap" tabindex="0" role="region" aria-label="Matriz de encuentros"><table class="rf-table rf-matrix"><thead><tr><th scope="col">Jugador</th>' +
      subset
        .map((p) => '<th scope="col">' + esc(name(p.id)) + '</th>')
        .join('') +
      '</tr></thead><tbody>' +
      subset
        .map(
          (p) =>
            '<tr><th scope="row">' +
            esc(name(p.id)) +
            '</th>' +
            subset
              .map((q) => {
                const v = h.map.get(p.id)[matrixMode].get(q.id) || 0;
                return (
                  '<td class="' +
                  (v ? 'rf-hit' : '') +
                  '">' +
                  (p.id === q.id ? '—' : v) +
                  '</td>'
                );
              })
              .join('') +
            '</tr>',
        )
        .join('') +
      '</tbody></table></div></section><section class="rf-card"><h2>Estadísticas por pista</h2>' +
      table(
        ['Pista', 'Partidos', 'Puntos totales'],
        s.courts.map((c) => [
          esc(c.name),
          h.courts.get(c.id)?.games || 0,
          h.courts.get(c.id)?.points || 0,
        ]),
      ) +
      '</section>'
    );
  }
  function historyPanel() {
    return (
      '<section class="rf-card"><h2>Historial completo</h2>' +
      table(
        [
          'Ronda',
          'Pista',
          'Pareja 1',
          'Pareja 2',
          'Marcador',
          'Estado',
          'Inicio',
          'Fin',
        ],
        s.rounds.flatMap((r) =>
          r.matches.map((m) => [
            r.number,
            esc(court(m.court)),
            esc(m.a.map(name).join(' + ')),
            esc(m.b.map(name).join(' + ')),
            m.result ? esc(m.result.pfA + '–' + m.result.pfB) : '—',
            esc(roundsLabels[m.status]),
            esc(dt(m.start)),
            esc(dt(m.end)),
          ]),
        ),
      ) +
      '<h3>Registro de incidencias</h3>' +
      table(
        ['Hora', 'Evento'],
        s.events.map((e) => [esc(dt(e.time)), esc(e.message)]),
      ) +
      '</section>'
    );
  }
  function reportSheets() {
    const h = C.history(s);
    const sheet = (title, headers, rows) => ({
      title,
      headers,
      rows,
      titlePrefix: 'AMERICANO MIXTO · ROTACIÓN FIJA',
    });
    const rankRows = (f) =>
      C.rank(s, f).map((p) => [
        p.position ?? '',
        p.id,
        name(p.id),
        p.group,
        genders[p.gender],
        p.played,
        p.wins,
        p.losses,
        p.draws,
        p.pf,
        p.pa,
        p.diff,
        p.winrate,
        Number(fmt(p.avg)),
        p.partners.size,
        p.rivals.size,
        p.rests,
      ]);
    const rh = [
      'Posición',
      'ID',
      'Jugador',
      'Grupo',
      'Género',
      'PJ',
      'PG',
      'PP',
      'Empates',
      'PF',
      'PC',
      'Dif.',
      '% victorias',
      'Dif. media',
      'Compañeros',
      'Rivales',
      'Descansos',
    ];
    return [
      sheet(
        'Informe',
        ['Campo', 'Valor'],
        [
          ['Torneo', s.name],
          ['Modalidad', 'Americano mixto — Rotación fija'],
          ['Versión', C.VERSION],
          ['Inicio previsto', s.start],
          ['Inicio real', dt(s.startedAt)],
          ['Fin real', dt(s.finishedAt)],
          ['Sistema', formats[s.scoring]],
          [
            'Diferencia mínima',
            s.scoring === 'time' ? 'No aplica' : s.winByTwo ? 2 : 1,
          ],
          ['Duración', s.duration],
          ['Transición', s.transition],
          ['Rondas previstas', s.roundCount],
          [
            'Rondas cerradas',
            s.rounds.filter((r) => r.status === 'done').length,
          ],
          ['Desempates', tieLabels[s.tie]],
          ['Semilla', s.draw?.seed ?? ''],
          ['Grupo fijo', s.fixedGroup],
        ],
      ),
      sheet(
        'Participantes',
        [
          'ID',
          'Nombre',
          'Apodo',
          'Género',
          'Nivel',
          'Estado',
          'Grupo',
          'Llegada',
        ],
        s.players.map((p) => [
          p.id,
          p.name,
          p.nickname,
          genders[p.gender],
          p.level,
          states[p.status],
          p.group,
          p.arrival,
        ]),
      ),
      sheet(
        'Sorteo',
        ['Grupo', 'Orden', 'ID', 'Nombre', 'Semilla', 'Confirmado'],
        ['A', 'B'].flatMap((g) =>
          (s.draw?.[g] || []).map((id, i) => [
            g,
            i + 1,
            id,
            name(id),
            s.draw.seed,
            s.draw.confirmed ? 'Sí' : 'No',
          ]),
        ),
      ),
      sheet(
        'Sorteo original',
        ['Grupo', 'Orden', 'ID', 'Jugador'],
        ['A', 'B'].flatMap((g) =>
          (s.draw?.original?.[g] || s.draw?.[g] || []).map((id, i) => [
            g,
            i + 1,
            id,
            name(id),
          ]),
        ),
      ),
      sheet(
        'Pistas',
        ['ID', 'Nombre', 'Activa', 'Partidos', 'Puntos'],
        s.courts.map((c) => [
          c.id,
          c.name,
          c.active ? 'Sí' : 'No',
          h.courts.get(c.id)?.games || 0,
          h.courts.get(c.id)?.points || 0,
        ]),
      ),
      sheet(
        'Calendario y resultados',
        [
          'Ronda',
          'Pista',
          'ID fijo 1',
          'Nombre fijo 1',
          'ID rotativo 1',
          'Nombre rotativo 1',
          'ID fijo 2',
          'Nombre fijo 2',
          'ID rotativo 2',
          'Nombre rotativo 2',
          'PF 1',
          'PF 2',
          'Sets',
          'Ganador',
          'Estado',
          'Inicio',
          'Fin',
        ],
        s.rounds.flatMap((r) =>
          r.matches.map((m) => [
            r.number,
            court(m.court),
            ...m.a.flatMap((id) => [id, name(id)]),
            ...m.b.flatMap((id) => [id, name(id)]),
            m.result?.pfA ?? '',
            m.result?.pfB ?? '',
            m.result?.sets.map((x) => x.join('-')).join(' / ') || '',
            m.result?.winner || '',
            roundsLabels[m.status],
            m.start || '',
            m.end || '',
          ]),
        ),
      ),
      sheet(
        'Descansos',
        ['Ronda', 'ID', 'Jugador', 'Estado ronda'],
        s.rounds.flatMap((r) =>
          r.rest.map((id) => [r.number, id, name(id), roundsLabels[r.status]]),
        ),
      ),
      ...[
        ['General', 'all'],
        ['Grupo A', 'A'],
        ['Grupo B', 'B'],
        ['Femenina', 'f'],
        ['Masculina', 'm'],
      ].map(([n, f]) => sheet(n, rh, rankRows(f))),
      sheet(
        'Parejas y compatibilidad',
        [
          'ID 1',
          'Jugador 1',
          'ID 2',
          'Jugador 2',
          'PJ',
          'Victorias',
          'PF',
          'PC',
          'Índice',
          'Confianza',
        ],
        [...h.pairs.values()].map((p) => [
          p.a,
          name(p.a),
          p.b,
          name(p.b),
          p.n,
          p.wins,
          p.for,
          p.against,
          C.compat(p),
          p.n >= 6 ? 'Alta' : p.n >= 3 ? 'Media' : 'Baja',
        ]),
      ),
      sheet(
        'Matriz compañeros',
        ['Jugador', ...s.players.map((p) => name(p.id))],
        s.players.map((p) => [
          name(p.id),
          ...s.players.map((q) => h.map.get(p.id).partners.get(q.id) || 0),
        ]),
      ),
      sheet(
        'Matriz rivales',
        ['Jugador', ...s.players.map((p) => name(p.id))],
        s.players.map((p) => [
          name(p.id),
          ...s.players.map((q) => h.map.get(p.id).rivals.get(q.id) || 0),
        ]),
      ),
      sheet(
        'Incidencias',
        ['Hora', 'Evento'],
        s.events.map((e) => [e.time, e.message]),
      ),
    ];
  }
  function dataPanel() {
    return (
      '<section class="rf-card"><h2>Excel, informes y copias</h2><p>Descarga una instantánea completa del torneo. Los archivos no modifican ningún Excel anterior. Guarda una copia JSON para recuperar el torneo en otro dispositivo.</p><div class="rf-actions">' +
      btn('xlsx', 'Descargar Excel (.xlsx)', '') +
      btn('csv', 'CSV · informe completo') +
      btn('backup', 'Copia JSON') +
      btn('print', 'Imprimir / Guardar PDF') +
      btn('copy-summary', 'Copiar clasificación') +
      '</div><label>Importar copia JSON<input type="file" id="rf-backup-file" accept=".json,application/json"></label></section><section class="rf-card"><h2>Historial de torneos guardados</h2>' +
      (archive.length
        ? table(
            ['Torneo', 'Fecha', 'Estado', 'Acción'],
            archive.map((x) => [
              esc(x.data.name),
              esc(dt(x.data.createdAt)),
              esc(x.data.phase),
              btn(
                'load-archive',
                'Recuperar',
                'secondary',
                'data-id="' + esc(x.data.id) + '"',
              ),
            ]),
          )
        : '<p class="rf-small">No hay torneos anteriores guardados.</p>') +
      '</section>'
    );
  }
  const tabs = {
    rounds: 'Rondas',
    players: 'Participantes y pistas',
    ranking: 'Clasificaciones',
    stats: 'Estadísticas',
    history: 'Historial',
    data: 'Excel y datos',
  };
  function render() {
    document.body.classList.toggle('rf-competition', s.phase !== 'setup');
    document.body.classList.toggle('rf-projection', projection);
    const focused = document.activeElement,
      focusSelector =
        focused && host.contains(focused)
          ? focused.id
            ? '#' + CSS.escape(focused.id)
            : focused.dataset.player
              ? '[data-player="' +
                focused.dataset.player +
                '"][data-field="' +
                focused.dataset.field +
                '"]'
              : focused.dataset.court
                ? '[data-court="' +
                  focused.dataset.court +
                  '"][data-field="' +
                  focused.dataset.field +
                  '"]'
                : focused.dataset.config
                  ? '[data-config="' + focused.dataset.config + '"]'
                  : null
          : null;
    host.setAttribute('aria-busy', 'false');
    const header =
      '<div class="rf-toolbar"><div><h2>' +
      esc(s.name) +
      '</h2><span class="rf-save ' +
      (saved ? '' : 'error') +
      '">' +
      (saved ? 'Guardado local automático' : 'Guardado no disponible') +
      '</span></div><div class="rf-actions">' +
      btn('new', 'Nuevo torneo') +
      (recoveryRaw ? btn('recovery', 'Descargar copia dañada') : '') +
      btn('backup', 'Copia JSON') +
      (s.phase === 'setup' && archive.length
        ? btn('show-archive', 'Historial de torneos')
        : '') +
      '<button type="button" class="rf-btn secondary" data-action="import-open">Importar JSON</button><input type="file" id="rf-header-backup" accept=".json,application/json" hidden></div></div>';
    let body = '';
    if (s.phase === 'setup') {
      const names = [
        'Torneo',
        'Participantes',
        'Pistas',
        'Sorteo y grupos',
        'Calendario',
      ];
      body =
        '<nav class="rf-stepper" aria-label="Pasos de preparación">' +
        names
          .map(
            (n, i) =>
              '<button data-action="step" data-id="' +
              i +
              '" ' +
              (i === s.step ? 'aria-current="step"' : '') +
              ' ' +
              (i > s.step ? 'disabled' : '') +
              '>' +
              (i + 1) +
              '. ' +
              n +
              '</button>',
          )
          .join('') +
        '</nav>' +
        [
          setupPanel,
          () => playersPanel(),
          () => courtsPanel(),
          drawPanel,
          () => roundsPanel(true),
        ][Math.min(4, s.step)]();
    } else {
      if (s.phase === 'finished')
        body +=
          '<div class="rf-ok">Torneo finalizado · ' +
          esc(dt(s.finishedAt)) +
          ' · Descarga el informe final desde Excel y datos.</div>';
      body +=
        '<nav class="rf-tabs" aria-label="Panel del torneo">' +
        Object.entries(tabs)
          .map(
            ([k, n]) =>
              '<button data-action="tab" data-id="' +
              k +
              '" ' +
              (s.tab === k ? 'aria-current="page"' : '') +
              '>' +
              n +
              '</button>',
          )
          .join('') +
        '</nav><div style="margin-top:16px">' +
        (
          {
            rounds: () => roundsPanel(),
            players: () => playersPanel(true) + courtsPanel(true),
            ranking: rankingPanel,
            stats: statsPanel,
            history: historyPanel,
            data: dataPanel,
          }[s.tab] || (() => roundsPanel())
        )() +
        '</div>' +
        (s.phase === 'live'
          ? '<div class="rf-actions">' +
            btn('finish-tournament', 'Finalizar torneo', 'danger') +
            '</div>'
          : '');
    }
    host.innerHTML = header + body;
    status.textContent = message;
    tick();
    if (focusSelector)
      host.querySelector(focusSelector)?.focus({ preventScroll: true });
  }
  function refresh(msg) {
    if (msg) notify(msg);
    save();
    render();
  }
  function safe(fn) {
    try {
      fn();
    } catch (e) {
      notify(e.message || 'No se pudo completar la acción.');
    }
  }
  function invalidate() {
    if (s.phase === 'setup') {
      s.draw = null;
      s.rounds = [];
      if (s.step > 3) s.step = 3;
    }
  }
  function nextStep() {
    if (s.step === 0) {
      if (!s.name.trim() || !s.start) throw Error('Indica nombre y fecha.');
      s.step = 1;
    } else if (s.step === 1) {
      if (
        s.players.filter((p) => !['withdrawn', 'reserve'].includes(p.status))
          .length < 4
      )
        throw Error('Registra al menos cuatro participantes.');
      s.step = 2;
    } else if (s.step === 2) {
      if (!s.courts.some((c) => c.active))
        throw Error('Activa al menos una pista.');
      s.step = 3;
    }
    refresh();
  }
  function parseText(text) {
    const lines = text
      .split(/\r?\n/)
      .map((x) => x.trim())
      .filter(Boolean);
    if (!lines.length) throw Error('El listado está vacío.');
    const parsed = [];
    for (let i = 0; i < lines.length; i++) {
      const parts = lines[i]
        .replace(/^\d+[.)]\s*/, '')
        .split(';')
        .map((x) => x.trim().replace(/^"|"$/g, ''));
      if (i === 0 && /^(nombre|name)$/i.test(parts[0]) && parts.length > 1)
        continue;
      const [name, gender = '?', level = 0, group = ''] = parts;
      if (
        !name ||
        name.length > 150 ||
        !['f', 'm', '?', ''].includes(gender) ||
        !['A', 'B', ''].includes(group)
      )
        throw Error('Línea ' + (i + 1) + ': usa nombre;f/m/?;nivel;A/B.');
      parsed.push({
        name,
        gender: gender || '?',
        level,
        group,
        locked: !!group,
      });
    }
    if (s.phase === 'finished')
      throw Error('Crea un torneo nuevo antes de importar participantes.');
    if (s.phase === 'live' && parsed.some((p) => !p.group))
      throw Error('En competición, cada alta importada necesita grupo A o B.');
    for (const p of parsed) C.addPlayer(s, p);
    invalidate();
    if (s.phase === 'live') C.audit(s, 'Altas por listado: ' + parsed.length);
    refresh(parsed.length + ' jugadores importados.' + autoRegenerate());
  }
  function autoRegenerate() {
    if (s.phase !== 'live') return '';
    try {
      C.generate(s);
      viewRound = (activeRound() || nextRound())?.number || viewRound;
      C.audit(
        s,
        'Rondas pendientes recalculadas por cambio de asistencia, grupos o pistas.',
      );
      return ' Calendario pendiente actualizado; verifica la equidad.';
    } catch (e) {
      s.rounds = s.rounds.filter((r) => r.status !== 'pending');
      return ' No se pueden generar rondas pendientes: ' + e.message;
    }
  }
  function regenerate() {
    C.generate(s);
    const r = activeRound() || nextRound();
    viewRound = r?.number || viewRound;
    C.audit(
      s,
      'Calendario pendiente recalculado; los resultados anteriores se conservan.',
    );
    refresh(
      'Rondas pendientes recalculadas. Revisa cambios en descansos y parejas.',
    );
  }
  function copyRound() {
    const r = s.rounds.find((x) => x.number === viewRound);
    if (!r) return;
    clipboard(
      s.name +
        ' · Ronda ' +
        r.number +
        '\n' +
        r.matches
          .map(
            (m) =>
              court(m.court) +
              ': ' +
              m.a.map(name).join(' + ') +
              ' vs ' +
              m.b.map(name).join(' + '),
          )
          .join('\n') +
        '\nDescansan: ' +
        (r.rest.map(name).join(', ') || 'Nadie'),
    );
  }
  function importBackup(file) {
    if (!file) return;
    file
      .text()
      .then((text) =>
        safe(() => {
          const restored = C.restore(JSON.parse(text));
          if (
            !confirm(
              '¿Recuperar este torneo? Se guardará el torneo actual en el historial.',
            )
          )
            return;
          archiveCurrent();
          s = restored;
          viewRound =
            (activeRound() || nextRound() || s.rounds.at(-1))?.number || 1;
          refresh('Copia recuperada.');
        }),
      )
      .catch(() => notify('No se pudo leer el archivo.'));
  }
  host.addEventListener('click', (e) => {
    const b = e.target.closest('button[data-action]');
    if (!b) return;
    const a = b.dataset.action,
      id = b.dataset.id;
    safe(() => {
      switch (a) {
        case 'show-archive': {
          const d = document.createElement('dialog');
          d.innerHTML =
            '<h2>Torneos guardados</h2>' +
            archive
              .map(
                (x) =>
                  '<p><strong>' +
                  esc(x.data.name) +
                  '</strong> · ' +
                  esc(dt(x.data.createdAt)) +
                  ' <button type="button" class="rf-btn secondary" data-load="' +
                  esc(x.data.id) +
                  '">Recuperar</button></p>',
              )
              .join('') +
            '<button type="button" class="rf-btn secondary" data-close>Cerrar</button>';
          document.body.append(d);
          d.addEventListener('click', (ev) => {
            const b = ev.target.closest('button');
            if (!b) return;
            if (b.hasAttribute('data-close')) d.close();
            else
              safe(() => {
                const found = archive.find((x) => x.data.id === b.dataset.load);
                if (found && confirm('¿Recuperar este torneo?')) {
                  const restored = C.restore(found);
                  archiveCurrent();
                  s = restored;
                  viewRound =
                    (activeRound() || nextRound() || s.rounds.at(-1))?.number ||
                    1;
                  d.close();
                  refresh('Torneo recuperado.');
                }
              });
          });
          d.addEventListener('close', () => d.remove());
          d.showModal();
          break;
        }
        case 'recovery':
          download(recoveryRaw, 'recovery.json', 'application/json');
          break;
        case 'import-open':
          document.getElementById('rf-header-backup').click();
          break;
        case 'projection':
          projection = !projection;
          render();
          break;
        case 'new':
          if (
            confirm(
              '¿Crear un torneo nuevo? La sesión actual se guardará en el historial.',
            )
          ) {
            archiveCurrent();
            s = C.fresh();
            viewRound = 1;
            refresh('Nuevo torneo.');
          }
          break;
        case 'demo':
          if (
            s.players.length &&
            !confirm('Sustituir la preparación por el caso de prueba?')
          )
            return;
          archiveCurrent();
          s = C.demo();
          refresh(
            'Ejemplo cargado. Confirma el género de Lix y gestiona la llegada de Regi.',
          );
          break;
        case 'next':
          nextStep();
          break;
        case 'back':
          s.step = Math.max(0, s.step - 1);
          refresh();
          break;
        case 'step':
          s.step = Number(id);
          refresh();
          break;
        case 'delete-player':
          s.players = s.players.filter((p) => p.id !== Number(id));
          invalidate();
          refresh();
          break;
        case 'withdraw':
          if (confirm('¿Retirar a ' + name(id) + ' de las rondas futuras?')) {
            person(id).status = 'withdrawn';
            C.audit(s, 'Retirada: ' + name(id));
            refresh('Participante retirado.' + autoRegenerate());
          }
          break;
        case 'import-text':
          parseText(document.getElementById('rf-import-text').value);
          break;
        case 'draw': {
          const raw = document.getElementById('rf-seed').value;
          const value = raw === '' ? C.seed() : Number(raw);
          if (!Number.isInteger(value) || value < 0 || value > 4294967295)
            throw Error('Semilla fuera del rango.');
          C.drawGroups(s, value);
          refresh('Sorteo realizado. Revisa los grupos.');
          break;
        }
        case 'manual': {
          if (!s.players.filter((p) => p.group).length)
            throw Error('Asigna primero grupos manualmente en Participantes.');
          const ids = s.players.filter(
            (p) => !['reserve', 'withdrawn'].includes(p.status),
          );
          s.draw = {
            seed: null,
            time: new Date().toISOString(),
            A: ids.filter((p) => p.group === 'A').map((p) => p.id),
            B: ids.filter((p) => p.group === 'B').map((p) => p.id),
            courts: s.courts.filter((c) => c.active).map((c) => c.id),
            confirmed: false,
            manual: true,
          };
          refresh('Asignación manual cargada.');
          break;
        }
        case 'confirm-draw':
          C.confirmDraw(s);
          C.generate(s);
          s.step = 4;
          viewRound = 1;
          refresh('Calendario generado.');
          break;
        case 'begin':
          s.phase = 'live';
          s.tab = 'rounds';
          refresh('Competición preparada. Puedes iniciar la primera ronda.');
          break;
        case 'tab':
          s.tab = id;
          refresh();
          break;
        case 'round-prev':
          viewRound--;
          render();
          break;
        case 'round-next':
          viewRound++;
          render();
          break;
        case 'start-round': {
          const r = s.rounds.find((x) => x.number === viewRound);
          const current = s.players
            .filter((p) => p.status === 'present')
            .map((p) => p.id)
            .sort((a, b) => a - b);
          const planned = [...r.eligible].sort((a, b) => a - b);
          if (
            JSON.stringify(current) !== JSON.stringify(planned) ||
            r.matches.some(
              (m) => !s.courts.find((c) => c.id === m.court)?.active,
            ) ||
            r.matches.some(
              (m) =>
                m.a.some(
                  (x) =>
                    person(x).group === person(m.a.find((y) => y !== x)).group,
                ) ||
                m.b.some(
                  (x) =>
                    person(x).group === person(m.b.find((y) => y !== x)).group,
                ),
            )
          )
            throw Error(
              'La asistencia, los grupos o las pistas han cambiado. Recalcula las rondas pendientes.',
            );
          const prev = s.rounds[r.number - 2];
          if (
            prev?.end &&
            Date.now() < Date.parse(prev.end) + s.transition * 60000 &&
            !confirm('Aún no termina la transición. ¿Iniciar antes?')
          )
            return;
          if (
            !s.startedAt &&
            Date.now() < Date.parse(s.start) &&
            !confirm('Aún no llega la hora prevista. ¿Iniciar ahora?')
          )
            return;
          C.startRound(s, r);
          refresh('Ronda iniciada.');
          break;
        }
        case 'pause': {
          const r = activeRound();
          if (r) {
            C.pauseRound(r);
            refresh();
          }
          break;
        }
        case 'finish-round': {
          const r = activeRound();
          if (!r) return;
          const incomplete = r.matches.some((m) => m.status !== 'done');
          if (
            incomplete &&
            !confirm(
              'Hay partidos sin resultado. ¿Confirmas omitirlos y continuar? No sumarán estadísticas.',
            )
          )
            return;
          C.finishRound(s, r, incomplete);
          viewRound = nextRound()?.number || r.number;
          refresh('Ronda finalizada.');
          break;
        }
        case 'regenerate':
          regenerate();
          break;
        case 'edit-score':
          setEdit = id;
          render();
          break;
        case 'edit-assign':
          editRound = viewRound;
          render();
          break;
        case 'copy-round':
          copyRound();
          break;
        case 'backup':
          download(
            JSON.stringify(C.backup(s), null, 2),
            'json',
            'application/json',
          );
          break;
        case 'load-archive': {
          const found = archive.find((x) => x.data.id === id);
          if (found && confirm('¿Recuperar este torneo del historial?')) {
            const restored = C.restore(found);
            archiveCurrent();
            s = restored;
            viewRound =
              (activeRound() || nextRound() || s.rounds.at(-1))?.number || 1;
            refresh('Torneo recuperado.');
          }
          break;
        }
        case 'xlsx': {
          if (s.players.length > 16383)
            throw Error(
              'El número de jugadores supera el límite de columnas de Excel.',
            );
          const bytes = window.AmericanoExcel.buildSheets(reportSheets());
          download(
            bytes,
            'xlsx',
            'application/vnd.openxmlformats-officedocument.spreadsheetml.sheet',
          );
          notify('Excel generado.');
          break;
        }
        case 'csv': {
          const cell = (x) =>
            '"' +
            String(x ?? '')
              .replace(/^[\t\r\n ]*[=+@-]/, "'$&")
              .replace(/"/g, '""') +
            '"';
          const csv = reportSheets()
            .map((sh) =>
              [
                cell(sh.title),
                sh.headers.map(cell).join(';'),
                ...sh.rows.map((r) => r.map(cell).join(';')),
              ].join('\r\n'),
            )
            .join('\r\n\r\n');
          download('\uFEFF' + csv, 'csv', 'text/csv;charset=utf-8');
          break;
        }
        case 'copy-summary':
          clipboard(
            s.name +
              ' · Clasificación\n' +
              C.rank(s)
                .filter((p) => p.played)
                .map(
                  (p) =>
                    p.position +
                    '. ' +
                    name(p.id) +
                    ' · ' +
                    p.pf +
                    ' pts · ' +
                    pct(p.winrate) +
                    ' vict.',
                )
                .join('\n'),
          );
          break;
        case 'print': {
          const print = document.createElement('div');
          print.id = 'rf-print-report';
          print.innerHTML =
            '<h1>' +
            esc(s.name) +
            '</h1>' +
            reportSheets()
              .filter((x) => !x.title.startsWith('Matriz'))
              .map(
                (sh) =>
                  '<section class="rf-card"><h2>' +
                  esc(sh.title) +
                  '</h2>' +
                  table(
                    sh.headers,
                    sh.rows.map((r) => r.map(esc)),
                  ) +
                  '</section>',
              )
              .join('');
          document.body.append(print);
          host.hidden = true;
          window.print();
          host.hidden = false;
          print.remove();
          break;
        }
        case 'finish-tournament':
          if (activeRound()) throw Error('Finaliza primero la ronda en curso.');
          if (
            confirm(
              '¿Finalizar el torneo? Las rondas pendientes se conservarán como no disputadas.',
            )
          ) {
            s.phase = 'finished';
            s.finishedAt = new Date().toISOString();
            s.tab = 'data';
            archiveCurrent();
            refresh('Torneo finalizado.');
          }
          break;
      }
    });
  });
  host.addEventListener('submit', (e) => {
    e.preventDefault();
    const f = e.target,
      data = new FormData(f);
    safe(() => {
      if (f.id === 'rf-add-player') {
        const raw = Object.fromEntries(data);
        if (s.phase !== 'setup' && !raw.group)
          throw Error('Asigna grupo A o B para incorporar al jugador.');
        C.addPlayer(s, { ...raw, locked: !!raw.group });
        invalidate();
        if (s.phase !== 'setup')
          C.audit(s, 'Alta: ' + raw.name + ' (grupo ' + raw.group + ').');
        refresh(
          s.phase === 'setup'
            ? 'Participante añadido.'
            : 'Alta registrada.' + autoRegenerate(),
        );
      }
      if (f.id === 'rf-add-courts') {
        const n = Number(data.get('count'));
        if (!Number.isInteger(n) || n < 1 || n > 500)
          throw Error('Cantidad no válida.');
        for (let i = 0; i < n; i++) {
          const id = s.nextCourt++;
          s.courts.push({ id, name: 'Pista ' + id, active: true });
        }
        invalidate();
        refresh('Pistas añadidas.' + autoRegenerate());
      }
      if (f.dataset.score) {
        const r = s.rounds.find((x) => x.number === Number(f.dataset.round)),
          m = r.matches.find((x) => x.id === f.dataset.score),
          sets = [];
        for (let i = 0; i < 3; i++) {
          const a = data.get('a' + i),
            b = data.get('b' + i);
          if (a === null && b === null) continue;
          if (a === '' && b === '') continue;
          if (a === '' || b === '')
            throw Error('Completa ambos marcadores del set.');
          sets.push([Number(a), Number(b)]);
        }
        if (m.result)
          C.audit(
            s,
            'Corrección de resultado en ronda ' +
              r.number +
              ', ' +
              court(m.court),
          );
        C.saveResult(s, r, m, sets);
        setEdit = '';
        refresh('Resultado registrado.');
      }
      if (f.id === 'rf-assign') {
        const r = s.rounds.find((x) => x.number === Number(f.dataset.round));
        const modified = C.copy(r);
        for (let i = 0; i < modified.matches.length; i++) {
          const m = modified.matches[i];
          m.a = [
            Number(data.get('p' + i + '_0')),
            Number(data.get('p' + i + '_1')),
          ];
          m.b = [
            Number(data.get('p' + i + '_2')),
            Number(data.get('p' + i + '_3')),
          ];
          m.fixed = [m.a[0], m.b[0]];
        }
        modified.rest = C.validateRound(
          modified,
          new Map(s.players.map((p) => [p.id, p.group])),
          s.courts.filter((c) => c.active).map((c) => c.id),
          r.eligible,
        );
        modified.mode = 'manual';
        const prior = s.rounds.slice(0, r.number - 1);
        const h = C.history(s, prior, true).map;
        modified.repeats = modified.matches.reduce(
          (n, m) =>
            n +
            Number(h.get(m.a[0]).partners.has(m.a[1])) +
            Number(h.get(m.b[0]).partners.has(m.b[1])),
          0,
        );
        // A manual pending round is preserved as a planning prefix only; it is not counted as played.
        const tmp = C.copy(s);
        tmp.rounds = [
          ...prior.filter((x) => x.status !== 'pending'),
          ...prior
            .filter((x) => x.status === 'pending')
            .map((x) => ({ ...x, status: 'planning' })),
          { ...modified, status: 'planning' },
        ];
        C.generate(tmp);
        s.rounds = tmp.rounds.map((x) =>
          x.status === 'planning' ? { ...x, status: 'pending' } : x,
        );
        editRound = 0;
        C.audit(s, 'Asignación manual en ronda ' + r.number);
        refresh('Distribución corregida.');
      }
    });
  });
  host.addEventListener('change', (e) => {
    const el = e.target;
    safe(() => {
      if (el.type === 'file') {
        const file = el.files?.[0];
        if (el.id === 'rf-import-file' && file)
          file
            .text()
            .then((t) => safe(() => parseText(t)))
            .catch(() => notify('No se pudo leer el listado.'));
        else importBackup(file);
        return;
      }
      if (el.id === 'rf-round-select') {
        viewRound = Number(el.value);
        render();
        return;
      }
      if (el.id === 'rf-rank-filter') {
        rankFilter = el.value;
        render();
        return;
      }
      if (el.id === 'rf-compat-filter') {
        compatFilter = el.value;
        render();
        return;
      }
      if (el.id === 'rf-matrix') {
        matrixMode = el.value;
        render();
        return;
      }
      if (el.id === 'rf-inspect') {
        inspectId = Number(el.value);
        render();
        return;
      }
      if (el.id === 'rf-player-search') {
        playerQuery = el.value;
        render();
        return;
      }
      if (el.dataset.config) {
        const k = el.dataset.config;
        let value = el.type === 'checkbox' ? el.checked : el.value;
        if (['duration', 'transition', 'roundCount', 'target'].includes(k)) {
          value = Number(value);
          const min = Number(el.min),
            max = Number(el.max);
          if (!Number.isInteger(value) || value < min || value > max)
            throw Error('Valor fuera del rango.');
        }
        s[k] = value;
        if (
          ['fixedGroup', 'balanced', 'allowExceptions'].includes(k) &&
          s.draw
        ) {
          s.draw.confirmed = false;
          s.rounds = [];
        }
        refresh();
        return;
      }
      if (el.dataset.player) {
        const p = person(el.dataset.player),
          k = el.dataset.field;
        if (!p) return;
        let val =
          el.type === 'checkbox'
            ? el.checked
            : k === 'level'
              ? Number(el.value)
              : el.value;
        if (k === 'name' && !val.trim())
          throw Error('El nombre no puede estar vacío.');
        if (k === 'group' && s.phase !== 'setup' && !val)
          throw Error('Un participante de competición debe tener grupo.');
        p[k] = val;
        if (k === 'group' && s.phase === 'setup' && s.step === 3) {
          s.draw.confirmed = false;
          s.rounds = [];
        } else if (s.phase === 'setup') invalidate();
        else C.audit(s, 'Cambio ' + k + ': ' + name(p.id) + ' · ' + val);
        refresh(
          s.phase === 'setup'
            ? ''
            : 'Cambio guardado.' +
                (['status', 'group'].includes(k) ? autoRegenerate() : ''),
        );
        return;
      }
      if (el.dataset.court) {
        const c = s.courts.find((x) => x.id === Number(el.dataset.court));
        const k = el.dataset.field;
        if (k === 'name' && !el.value.trim())
          throw Error('El nombre de pista no puede estar vacío.');
        c[k] = el.type === 'checkbox' ? el.checked : el.value;
        invalidate();
        if (s.phase !== 'setup')
          C.audit(
            s,
            'Pista ' + c.name + ' · ' + (c.active ? 'activa' : 'retirada'),
          );
        refresh(
          k === 'active'
            ? 'Pista actualizada.' + autoRegenerate()
            : 'Nombre de pista guardado.',
        );
      }
    });
  });
  function tick() {
    const r = activeRound(),
      clock = document.getElementById('rf-clock');
    if (clock && r) {
      const ms =
        r.status === 'paused'
          ? r.remaining
          : Math.max(0, r.deadline - Date.now());
      const seconds = Math.ceil(ms / 1000);
      clock.textContent =
        Math.floor(seconds / 60)
          .toString()
          .padStart(2, '0') +
        ':' +
        (seconds % 60).toString().padStart(2, '0') +
        (r.status === 'paused'
          ? ' · Pausa'
          : seconds === 0
            ? ' · Tiempo cumplido'
            : '');
      document.querySelectorAll('.rf-card-clock').forEach(
        (el) =>
          (el.textContent =
            ' · ' +
            Math.floor(seconds / 60)
              .toString()
              .padStart(2, '0') +
            ':' +
            (seconds % 60).toString().padStart(2, '0')),
      );
    }
    const trans = document.getElementById('rf-transition'),
      prev = s.rounds.filter((r) => r.status === 'done').at(-1);
    if (trans && prev?.end) {
      const sec = Math.max(
        0,
        Math.ceil(
          (Date.parse(prev.end) + s.transition * 60000 - Date.now()) / 1000,
        ),
      );
      trans.textContent = sec
        ? 'Transición: ' +
          Math.floor(sec / 60) +
          ':' +
          String(sec % 60).padStart(2, '0')
        : 'Transición completada';
    }
  }
  save();
  render();
  if (message) notify(message);
  setInterval(tick, 1000);
  window.addEventListener('storage', (e) => {
    if (e.key !== STORE || !e.newValue) return;
    safe(() => {
      const updated = C.restore(JSON.parse(e.newValue));
      s = updated;
      viewRound =
        (activeRound() || nextRound() || s.rounds.at(-1))?.number || 1;
      notify('Sesión actualizada desde otra pestaña de este navegador.');
      render();
    });
  });
})();
