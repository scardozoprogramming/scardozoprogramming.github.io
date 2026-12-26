/* Volley Beach Santi — Americano mixto: motor puro, sin dependencias. */
(function (root, factory) {
  const api = factory();
  if (typeof module === 'object' && module.exports) module.exports = api;
  else root.FixedRotation = api;
})(typeof globalThis === 'object' ? globalThis : this, () => {
  'use strict';
  const VERSION = '1.0.0',
    SCHEMA = 'volleyplaya-fixed-rotation',
    key = (a, b) => (a < b ? a + ':' + b : b + ':' + a);
  const copy = (x) => JSON.parse(JSON.stringify(x));
  const range = (n) => Array.from({ length: n }, (_, i) => i);
  const now = () => new Date().toISOString();
  const localTime = () => {
    const d = new Date();
    return new Date(d - d.getTimezoneOffset() * 60000)
      .toISOString()
      .slice(0, 16);
  };
  const fail = (msg) => {
    throw new Error(msg);
  };
  function fresh() {
    return {
      id:
        globalThis.crypto?.randomUUID?.() ||
        'torneo-' + Date.now() + '-' + Math.random().toString(36).slice(2),
      version: VERSION,
      createdAt: now(),
      phase: 'setup',
      step: 0,
      name: 'Americano mixto',
      start: localTime(),
      duration: 15,
      transition: 2,
      roundCount: 12,
      scoring: 'time',
      winByTwo: true,
      target: 15,
      tie: 'winrate',
      fixedGroup: 'A',
      balanced: false,
      allowExceptions: false,
      players: [],
      courts: [
        { id: 1, name: 'Pista 1', active: true },
        { id: 2, name: 'Pista 2', active: true },
      ],
      nextPlayer: 1,
      nextCourt: 3,
      draw: null,
      rounds: [],
      events: [],
      finishedAt: null,
      startedAt: null,
      tab: 'rounds',
    };
  }
  function seed() {
    const a = new Uint32Array(1);
    if (globalThis.crypto?.getRandomValues)
      globalThis.crypto.getRandomValues(a);
    else a[0] = (Math.random() * 4294967296) >>> 0;
    return a[0];
  }
  function rng(s) {
    let x = s >>> 0;
    return () => {
      x = (x + 0x9e3779b9) >>> 0;
      let z = x;
      z = Math.imul(z ^ (z >>> 16), 0x21f0aaad);
      z = Math.imul(z ^ (z >>> 15), 0x735a2d97);
      return (z ^ (z >>> 15)) >>> 0;
    };
  }
  function shuffle(list, r) {
    const a = [...list];
    for (let i = a.length - 1; i > 0; i--) {
      const lim = 4294967296 - (4294967296 % (i + 1));
      let v;
      do {
        v = r();
      } while (v >= lim);
      const j = v % (i + 1);
      [a[i], a[j]] = [a[j], a[i]];
    }
    return a;
  }
  function addPlayer(s, raw) {
    const name = String(raw.name || '').trim();
    if (!name || name.length > 150)
      fail('Escribe un nombre válido (hasta 150 caracteres).');
    const p = {
      id: s.nextPlayer++,
      name,
      nickname: String(raw.nickname || '')
        .trim()
        .slice(0, 150),
      gender: ['f', 'm', '?'].includes(raw.gender) ? raw.gender : '?',
      level: Math.max(0, Math.min(5, Number(raw.level) || 0)),
      status: raw.status || 'present',
      arrival: raw.arrival || '',
      group: raw.group || '',
      locked: !!raw.locked,
    };
    s.players.push(p);
    return p;
  }
  function audit(s, msg) {
    s.events.push({ time: now(), message: msg });
  }
  function available(p) {
    return p.status === 'present';
  }
  function drawGroups(s, drawSeed = seed()) {
    const pool = s.players.filter(
      (p) => !['withdrawn', 'reserve'].includes(p.status),
    );
    const pending = pool.filter((p) => p.gender === '?');
    const women = pool.filter((p) => p.gender === 'f');
    const n = pool.length;
    const target = Math.ceil(n / 2);
    if (n < 4) fail('Registra al menos cuatro participantes.');
    if (
      !s.allowExceptions &&
      (n % 2 || pending.length || women.length > target)
    )
      fail(
        'Hay participantes impares, género pendiente o más mujeres que plazas en A. Confirma los géneros, deja reservas fuera del torneo o autoriza explícitamente una división excepcional.',
      );
    const groupA = [],
      groupB = [],
      unassigned = [],
      random = rng(drawSeed);
    for (const p of pool) {
      if (p.locked && p.group) {
        if (p.gender === 'f' && p.group !== 'A' && !s.allowExceptions)
          fail(
            'Una mujer bloqueada en B contradice la regla. Desbloquéala o autoriza excepción.',
          );
        (p.group === 'A' ? groupA : groupB).push(p);
      } else if (p.gender === 'f') groupA.push(p);
      else unassigned.push(p);
    }
    if (
      !s.allowExceptions &&
      (groupA.length > target || groupB.length > n - target)
    )
      fail('Los bloqueos impiden equilibrar los grupos.');
    for (const p of shuffle(
      unassigned.sort((a, b) => a.id - b.id),
      random,
    )) {
      (groupA.length < target ? groupA : groupB).push(p);
    }
    if (!s.allowExceptions && groupA.length !== groupB.length)
      fail('Los grupos no son iguales.');
    if (groupA.length < 2 || groupB.length < 2)
      fail('Cada grupo necesita al menos dos personas.');
    const ordered = (arr) => {
      const out = shuffle(arr, random);
      if (!s.balanced) return out.map((p) => p.id);
      out.sort((a, b) => (b.level || 3) - (a.level || 3));
      const res = [];
      while (out.length) {
        res.push(out.shift().id);
        if (out.length) res.push(out.pop().id);
      }
      return res;
    };
    const A = ordered(groupA),
      B = ordered(groupB),
      courts = shuffle(
        s.courts.filter((c) => c.active).map((c) => c.id),
        random,
      );
    for (const p of pool) p.group = A.includes(p.id) ? 'A' : 'B';
    s.draw = {
      seed: drawSeed >>> 0,
      time: now(),
      A,
      B,
      courts,
      confirmed: false,
      original: { A: [...A], B: [...B], courts: [...courts] },
      balanced: s.balanced,
      exceptions: s.allowExceptions,
      inputs: pool.map((p) => ({
        id: p.id,
        gender: p.gender,
        level: p.level,
        locked: p.locked,
        group: p.locked ? p.group : null,
      })),
      fixedGroup: s.fixedGroup,
    };
    s.rounds = [];
    audit(s, 'Sorteo ' + s.draw.seed + ' generado.');
    return s.draw;
  }
  function confirmDraw(s) {
    if (!s.draw) fail('Realiza el sorteo primero.');
    const A = s.players.filter(
        (p) => !['withdrawn', 'reserve'].includes(p.status) && p.group === 'A',
      ),
      B = s.players.filter(
        (p) => !['withdrawn', 'reserve'].includes(p.status) && p.group === 'B',
      );
    if (
      A.length + B.length !==
        s.players.filter((p) => !['withdrawn', 'reserve'].includes(p.status))
          .length ||
      Math.min(A.length, B.length) < 2
    )
      fail('Asigna a todas las personas y deja al menos dos en cada grupo.');
    if (
      !s.allowExceptions &&
      (A.length !== B.length ||
        A.some((p) => p.gender === '?') ||
        B.some((p) => p.gender !== 'm'))
    )
      fail(
        'La distribución no cumple las reglas normales. Autoriza la excepción si procede.',
      );
    const merge = (old, arr) => [
      ...old.filter((id) => arr.some((p) => p.id === id)),
      ...arr.filter((p) => !old.includes(p.id)).map((p) => p.id),
    ];
    s.draw.A = merge(s.draw.A, A);
    s.draw.B = merge(s.draw.B, B);
    s.draw.confirmed = true;
    s.draw.confirmedAt = now();
    s.draw.confirmedGroups = { A: [...s.draw.A], B: [...s.draw.B] };
    s.draw.confirmedRoles = s.fixedGroup;
    audit(s, 'Grupos confirmados.');
    return s.draw;
  }
  function history(s, rounds = s.rounds, planned = false) {
    const map = new Map(
      s.players.map((p) => [
        p.id,
        {
          id: p.id,
          played: 0,
          wins: 0,
          losses: 0,
          draws: 0,
          pf: 0,
          pa: 0,
          rests: 0,
          streak: 0,
          partners: new Map(),
          rivals: new Map(),
          rating: 1000 + ((p.level || 3) - 3) * 26,
        },
      ]),
    );
    const pairs = new Map();
    const courts = new Map();
    for (const r of rounds) {
      const counted =
        r.status === 'done' ||
        r.status === 'live' ||
        r.status === 'paused' ||
        planned;
      if (!counted) continue;
      if (r.status === 'done' || planned) {
        for (const id of r.rest || []) {
          const p = map.get(id);
          if (p) {
            p.rests++;
            p.streak++;
          }
        }
      }
      for (const m of r.matches) {
        if (m.status !== 'done' && !planned) continue;
        if (m.status === 'skipped') continue;
        const a = m.a,
          b = m.b;
        const scored = m.status === 'done' && m.result;
        const ra = a.reduce((n, id) => n + map.get(id).rating, 0) / 2,
          rb = b.reduce((n, id) => n + map.get(id).rating, 0) / 2;
        const exp = 1 / (1 + 10 ** ((rb - ra) / 400));
        const sa = scored ? m.result.pfA : 0,
          sb = scored ? m.result.pfB : 0;
        const winner = scored ? m.result.winner : null;
        for (const [team, opp, forP, against, e, side] of [
          [a, b, sa, sb, exp, 'a'],
          [b, a, sb, sa, 1 - exp, 'b'],
        ]) {
          const k = key(...team);
          const t = pairs.get(k) || {
            a: Math.min(...team),
            b: Math.max(...team),
            n: 0,
            wins: 0,
            for: 0,
            against: 0,
            expected: 0,
          };
          if (scored) {
            t.n++;
            t.wins += winner === side ? 1 : 0;
            t.for += forP;
            t.against += against;
            t.expected += e;
            pairs.set(k, t);
          }
          for (const id of team) {
            const p = map.get(id);
            p.played++;
            p.streak = 0;
            const mate = team.find((x) => x !== id);
            p.partners.set(mate, (p.partners.get(mate) || 0) + 1);
            for (const rival of opp)
              p.rivals.set(rival, (p.rivals.get(rival) || 0) + 1);
            if (scored) {
              const win = winner === side;
              p.wins += Number(win);
              p.losses += Number(winner !== side && winner !== 'draw');
              p.draws += Number(winner === 'draw');
              p.pf += forP;
              p.pa += against;
              p.rating = Math.max(
                400,
                Math.min(1700, p.rating + 24 * (Number(win) - e)),
              );
            }
          }
        }
        if (scored) {
          const c = courts.get(m.court) || { id: m.court, games: 0, points: 0 };
          c.games++;
          c.points += sa + sb;
          courts.set(m.court, c);
        }
      }
    }
    return { map, pairs, courts };
  }
  function compat(t) {
    return t?.n
      ? Math.max(
          5,
          Math.min(
            95,
            Math.round(
              50 +
                (t.n / (t.n + 4)) *
                  ((t.wins / t.n - t.expected / t.n) * 95 +
                    ((t.for - t.against) / t.n) * 1.4),
            ),
          ),
        )
      : null;
  }
  function rank(s, filter = 'all') {
    const { map } = history(s);
    const v = s.players
      .filter(
        (p) => filter === 'all' || p.group === filter || p.gender === filter,
      )
      .map((p) => {
        const t = map.get(p.id);
        return {
          ...p,
          ...t,
          diff: t.pf - t.pa,
          winrate: t.played ? t.wins / t.played : 0,
          avg: t.played ? (t.pf - t.pa) / t.played : 0,
        };
      });
    const fields = {
      winrate: ['winrate', 'avg', 'wins', 'pf'],
      avg: ['avg', 'winrate', 'wins', 'pf'],
      points: ['pf', 'diff', 'wins'],
      wins: ['wins', 'diff', 'pf'],
    }[s.tie] || ['winrate', 'avg', 'wins', 'pf'];
    const compare = (a, b) =>
      Number(b.played > 0) - Number(a.played > 0) ||
      fields.reduce((n, f) => n || b[f] - a[f], 0);
    v.sort((a, b) => compare(a, b) || a.id - b.id);
    v.forEach(
      (p, i) =>
        (p.position = !p.played
          ? null
          : i && compare(v[i - 1], p) === 0
            ? v[i - 1].position
            : i + 1),
    );
    return v;
  }
  /* Hungarian: exact minimum-cost assignment of rotators to two slots per active court plus rest slots. */
  function assign(cost) {
    const n = cost.length;
    if (!n) return [];
    const u = Array(n + 1).fill(0),
      v = u.slice(),
      p = u.slice(),
      way = u.slice();
    for (let i = 1; i <= n; i++) {
      p[0] = i;
      let j0 = 0;
      const min = Array(n + 1).fill(Infinity),
        used = Array(n + 1).fill(false);
      do {
        used[j0] = true;
        const i0 = p[j0];
        let delta = Infinity,
          j1 = 0;
        for (let j = 1; j <= n; j++)
          if (!used[j]) {
            const cur = cost[i0 - 1][j - 1] - u[i0] - v[j];
            if (cur < min[j]) {
              min[j] = cur;
              way[j] = j0;
            }
            if (min[j] < delta) {
              delta = min[j];
              j1 = j;
            }
          }
        for (let j = 0; j <= n; j++)
          if (used[j]) {
            u[p[j]] += delta;
            v[j] -= delta;
          } else min[j] -= delta;
        j0 = j1;
      } while (p[j0]);
      do {
        const j1 = way[j0];
        p[j0] = p[j1];
        j0 = j1;
      } while (j0);
    }
    const result = Array(n);
    for (let j = 1; j <= n; j++) result[p[j] - 1] = j - 1;
    return result;
  }
  function ordered(s, g) {
    const ids = s.draw[g] || [];
    const active = s.players
      .filter((p) => p.group === g && available(p))
      .map((p) => p.id);
    return [
      ...ids.filter((id) => active.includes(id)),
      ...active.filter((id) => !ids.includes(id)),
    ];
  }
  function validateRound(r, groupBy, courtIds, eligible) {
    const seen = new Set(),
      used = new Set();
    for (const m of r.matches) {
      if (!courtIds.includes(m.court) || used.has(m.court))
        fail('Pista duplicada o no disponible.');
      used.add(m.court);
      if (m.a.length !== 2 || m.b.length !== 2)
        fail('Cada equipo debe tener dos integrantes.');
      for (const team of [m.a, m.b]) {
        if (
          !['A', 'B'].includes(groupBy.get(team[0])) ||
          !['A', 'B'].includes(groupBy.get(team[1])) ||
          groupBy.get(team[0]) === groupBy.get(team[1])
        )
          fail('Una pareja necesita un jugador de cada grupo.');
        for (const id of team) {
          if (!eligible.includes(id) || seen.has(id))
            fail('Participante no disponible o asignado dos veces.');
          seen.add(id);
        }
      }
    }
    return eligible.filter((id) => !seen.has(id));
  }
  function generate(s) {
    if (!s.draw?.confirmed) fail('Confirma los grupos antes de generar.');
    if (s.rounds.filter((r) => r.status !== 'pending').length >= s.roundCount)
      return (s.rounds = s.rounds.filter((r) => r.status !== 'pending'));
    const fixed = ordered(s, s.fixedGroup),
      rot = ordered(s, s.fixedGroup === 'A' ? 'B' : 'A'),
      eligible = [...fixed, ...rot],
      courts = s.draw.courts.filter((id) =>
        s.courts.some((c) => c.id === id && c.active),
      );
    for (const c of s.courts)
      if (c.active && !courts.includes(c.id)) courts.push(c.id);
    const capacity = Math.min(
      courts.length,
      Math.floor(fixed.length / 2),
      Math.floor(rot.length / 2),
    );
    if (!capacity)
      fail(
        'No hay suficientes jugadores disponibles en ambos grupos o no hay pistas.',
      );
    const groups = new Map(s.players.map((p) => [p.id, p.group]));
    const locked = s.rounds.filter((r) => r.status !== 'pending');
    const out = [...locked];
    for (let index = locked.length; index < s.roundCount; index++) {
      const h = history(s, out, true).map;
      const virtual = Math.ceil(fixed.length / 2),
        full =
          fixed.length === rot.length &&
          fixed.length % 2 === 0 &&
          capacity === virtual;
      // Logical home positions, stable until availability changes; an odd fixed group rotates its unpaired bye.
      let f = [...fixed];
      if (f.length % 2) {
        const bye = index % f.length;
        f = f.filter((_, i) => i !== bye).concat(f[bye]);
      }
      const pods = range(Math.floor(f.length / 2)).map((i) => ({
        i,
        ids: f.slice(i * 2, i * 2 + 2),
      }));
      const priority = (p) =>
        p.ids.reduce(
          (n, id) =>
            n +
            100 * h.get(id).streak +
            10 * h.get(id).rests -
            h.get(id).played,
          0,
        );
      let picked = pods
        .sort(
          (a, b) =>
            priority(b) - priority(a) ||
            ((a.i - index + virtual * 10000) % virtual) -
              ((b.i - index + virtual * 10000) % virtual),
        )
        .slice(0, capacity)
        .sort((a, b) => a.i - b.i);
      const used = new Set();
      for (const p of picked) {
        const preferred = courts[p.i % courts.length];
        if (!used.has(preferred)) {
          p.court = preferred;
          used.add(preferred);
        }
      }
      for (const p of picked)
        if (!p.court) {
          p.court = courts.find((c) => !used.has(c));
          used.add(p.court);
        }
      const slots = picked.flatMap((p) =>
        p.ids.map((id, j) => ({ id, other: p.ids[1 - j], pod: p.i, pos: j })),
      );
      const c = virtual,
        turn = Math.floor(index / c) % 2,
        offset = index % c;
      const preferred = (slot) =>
        rot[((slot.pod - offset + c) % c) * 2 + (slot.pos ^ turn)];
      let assignment = slots.map(preferred);
      const exact =
        full &&
        new Set(assignment).size === slots.length &&
        assignment.every((id, i) => !h.get(id).partners.has(slots[i].id));
      // Once ideal rotation would repeat (limited courts/incidents), choose least-repeated partner globally.
      if (!exact) {
        const allSlots = [
          ...slots,
          ...range(rot.length - slots.length).map(() => null),
        ];
        const repeatWeight = (rot.length + 1) * (index + 1) * 200000;
        const costs = rot.map((id, i) =>
          allSlots.map((slot) => {
            const p = h.get(id);
            if (!slot) return p.streak * 100000 + (p.rests - p.played) * 1000;
            const repeat = p.partners.get(slot.id) || 0;
            return (
              Number(repeat > 0) * repeatWeight +
              repeat * 10000 +
              (p.rivals.get(slot.other) || 0) * 200 +
              (preferred(slot) === id ? 0 : 20) +
              (s.balanced
                ? Math.abs(
                    (s.players.find((x) => x.id === id).level || 3) +
                      (s.players.find((x) => x.id === slot.id).level || 3) -
                      6,
                  )
                : 0) +
              i / 1000
            );
          }),
        );
        // For full unchanged configurations, retain the two-lap rotation even after all pairs have been exhausted.
        if (
          !full ||
          !slots.every((slot) => h.get(slot.id).partners.size >= rot.length) ||
          !assignment.every(Boolean) ||
          new Set(assignment).size !== slots.length
        ) {
          const match = assign(costs);
          assignment = Array(slots.length);
          match.forEach((j, i) => {
            if (j < slots.length) assignment[j] = rot[i];
          });
          // Deterministic local search for rotator-vs-rotator variety while keeping partner-repeat counts and rest decisions unchanged.
          const byId = new Map(rot.map((id, i) => [id, i]));
          const rivalry = (a, b) => h.get(a).rivals.get(b) || 0;
          for (let pass = 0; pass < 2; pass++) {
            let changed = false;
            for (let i = 0; i < assignment.length; i++)
              for (let j = i + 1; j < assignment.length; j++) {
                if (i >> 1 === j >> 1) continue;
                const a = assignment[i],
                  b = assignment[j],
                  ai = byId.get(a),
                  bi = byId.get(b),
                  x = assignment[i ^ 1],
                  y = assignment[j ^ 1];
                const oldCost =
                    costs[ai][i] +
                    costs[bi][j] +
                    200 * (rivalry(a, x) + rivalry(b, y)),
                  newCost =
                    costs[ai][j] +
                    costs[bi][i] +
                    200 * (rivalry(b, x) + rivalry(a, y));
                const oldRep =
                    Number(h.get(a).partners.has(slots[i].id)) +
                    Number(h.get(b).partners.has(slots[j].id)),
                  newRep =
                    Number(h.get(a).partners.has(slots[j].id)) +
                    Number(h.get(b).partners.has(slots[i].id));
                if (newRep === oldRep && newCost < oldCost) {
                  assignment[i] = b;
                  assignment[j] = a;
                  changed = true;
                }
              }
            if (!changed) break;
          }
        }
      }
      const matches = picked.map((p, j) => ({
        id: 'r' + (index + 1) + 'c' + p.court,
        court: p.court,
        a: [p.ids[0], assignment[j * 2]],
        b: [p.ids[1], assignment[j * 2 + 1]],
        fixed: [...p.ids],
        status: 'pending',
        result: null,
        start: null,
        end: null,
      }));
      const r = {
        number: index + 1,
        status: 'pending',
        matches,
        eligible: [...eligible],
        rest: [],
        fixedGroup: s.fixedGroup,
        mode: exact ? 'strict' : full ? 'cycle/optimized' : 'optimized',
        repeats: matches.reduce(
          (n, m) =>
            n +
            m.a.slice(1).filter((id) => h.get(id).partners.has(m.a[0])).length +
            m.b.slice(1).filter((id) => h.get(id).partners.has(m.b[0])).length,
          0,
        ),
        start: null,
        end: null,
        remaining: null,
        deadline: null,
      };
      r.rest = validateRound(r, groups, courts, eligible);
      out.push(r);
    }
    s.rounds = out;
    return out;
  }
  function scoreResult(s, sets) {
    if (!Array.isArray(sets) || !sets.length || sets.length > 3)
      fail('Introduce un marcador válido.');
    let pfA = 0,
      pfB = 0,
      wa = 0,
      wb = 0;
    for (const [setIndex, [a, b]] of sets.entries()) {
      if (
        !Number.isSafeInteger(a) ||
        !Number.isSafeInteger(b) ||
        a < 0 ||
        b < 0 ||
        a > 999 ||
        b > 999
      )
        fail('Usa puntos enteros entre 0 y 999.');
      if (s.scoring !== 'time') {
        const target =
          s.scoring === 'sets'
            ? setIndex === 2
              ? 15
              : 21
            : s.scoring === 'custom'
              ? s.target
              : Number(s.scoring);
        const high = Math.max(a, b),
          low = Math.min(a, b),
          margin = s.winByTwo ? 2 : 1;
        if (
          high < target ||
          high - low < margin ||
          (margin === 1 && high !== target) ||
          (margin === 2 && high > target && high - low !== 2)
        )
          fail(
            'Marcador final no válido: alcanza el objetivo con la diferencia configurada.',
          );
      }
      pfA += a;
      pfB += b;
      wa += Number(a > b);
      wb += Number(b > a);
    }
    if (s.scoring === 'sets') {
      if (
        sets.length < 2 ||
        Math.max(wa, wb) !== 2 ||
        (sets.length === 3 &&
          sets[0][0] > sets[0][1] &&
          sets[1][0] > sets[1][1]) ||
        (sets.length === 3 &&
          sets[0][0] < sets[0][1] &&
          sets[1][0] < sets[1][1])
      )
        fail('Registra dos sets ganados; el tercero solo si hay empate 1–1.');
    } else if (sets.length !== 1)
      fail('Este formato admite un único marcador.');
    return {
      sets,
      pfA,
      pfB,
      winner:
        s.scoring === 'sets'
          ? wa > wb
            ? 'a'
            : 'b'
          : pfA > pfB
            ? 'a'
            : pfB > pfA
              ? 'b'
              : 'draw',
    };
  }
  function startRound(s, r, time = Date.now()) {
    if (
      s.phase === 'finished' ||
      r.status !== 'pending' ||
      s.rounds.some((x) => x.number < r.number && x.status !== 'done') ||
      s.rounds.some((x) => ['live', 'paused'].includes(x.status))
    )
      fail('Finaliza la ronda anterior antes de iniciar.');
    r.status = 'live';
    r.start = new Date(time).toISOString();
    r.deadline = time + s.duration * 60000;
    for (const m of r.matches) {
      m.status = 'live';
      m.start = r.start;
    }
    s.phase = 'live';
    s.startedAt ||= r.start;
    audit(s, 'Ronda ' + r.number + ' iniciada.');
  }
  function pauseRound(r, time = Date.now()) {
    if (r.status === 'live') {
      r.remaining = Math.max(0, r.deadline - time);
      r.deadline = null;
      r.status = 'paused';
    } else if (r.status === 'paused') {
      r.deadline = time + r.remaining;
      r.status = 'live';
    }
  }
  function saveResult(s, r, m, sets, time = Date.now()) {
    if (
      !['live', 'paused', 'done'].includes(r.status) ||
      m.status === 'skipped'
    )
      fail('Inicia la ronda para registrar el resultado.');
    m.result = scoreResult(s, sets);
    m.status = 'done';
    m.end ||= new Date(time).toISOString();
  }
  function finishRound(s, r, force = false, time = Date.now()) {
    if (!['live', 'paused'].includes(r.status))
      fail('La ronda no está en juego.');
    if (r.matches.some((m) => m.status !== 'done') && !force)
      fail('Faltan resultados.');
    for (const m of r.matches)
      if (m.status !== 'done') {
        m.status = 'skipped';
        m.end = new Date(time).toISOString();
      }
    r.status = 'done';
    r.end = new Date(time).toISOString();
    r.deadline = null;
    audit(
      s,
      'Ronda ' +
        r.number +
        ' cerrada' +
        (force ? ' con autorización de omitir resultados.' : '.'),
    );
  }
  function backup(s) {
    return { schema: SCHEMA, version: VERSION, data: copy(s) };
  }
  function restore(doc) {
    if (
      doc?.schema !== SCHEMA ||
      !doc.data ||
      doc.version?.split('.')[0] !== '1'
    )
      fail('Formato de copia no compatible.');
    const s = doc.data;
    if (typeof s.winByTwo === 'undefined') s.winByTwo = false;
    if (typeof s.winByTwo !== 'boolean') fail('Regla de puntuación inválida.');
    if (
      !Array.isArray(s.players) ||
      !Array.isArray(s.courts) ||
      !Array.isArray(s.rounds) ||
      !Array.isArray(s.events) ||
      !['setup', 'live', 'finished'].includes(s.phase) ||
      !['A', 'B'].includes(s.fixedGroup) ||
      !Number.isInteger(s.roundCount) ||
      s.roundCount < 1 ||
      s.roundCount > 10000 ||
      !Number.isFinite(s.duration) ||
      s.duration <= 0 ||
      s.players.length > 5000
    )
      fail('Copia incompleta.');
    if (
      typeof s.id !== 'string' ||
      typeof s.name !== 'string' ||
      s.name.length > 150 ||
      !['time', '15', '21', 'custom', 'sets'].includes(s.scoring) ||
      !['winrate', 'avg', 'points', 'wins'].includes(s.tie) ||
      !Number.isInteger(s.target) ||
      s.target < 1 ||
      s.target > 999 ||
      !Number.isFinite(s.transition) ||
      s.transition < 0 ||
      !Number.isInteger(s.step) ||
      s.step < 0 ||
      s.step > 4 ||
      !['rounds', 'players', 'ranking', 'stats', 'history', 'data'].includes(
        s.tab,
      )
    )
      fail('Configuración no válida.');
    const ids = s.players.map((p) => p.id),
      courtIds = s.courts.map((c) => c.id);
    if (
      new Set(ids).size !== ids.length ||
      new Set(courtIds).size !== courtIds.length ||
      s.players.some(
        (p) =>
          !Number.isSafeInteger(p.id) ||
          typeof p.name !== 'string' ||
          p.name.length > 150 ||
          !['f', 'm', '?'].includes(p.gender) ||
          !['present', 'absent', 'withdrawn', 'reserve'].includes(p.status) ||
          !['', 'A', 'B'].includes(p.group),
      )
    )
      fail('Participantes no válidos.');
    if (
      s.courts.some(
        (c) =>
          !Number.isSafeInteger(c.id) ||
          typeof c.name !== 'string' ||
          c.name.length > 100 ||
          typeof c.active !== 'boolean',
      )
    )
      fail('Pistas no válidas.');
    if (
      s.draw &&
      (!Array.isArray(s.draw.A) ||
        !Array.isArray(s.draw.B) ||
        !Array.isArray(s.draw.courts) ||
        [...s.draw.A, ...s.draw.B].some((id) => !ids.includes(id)) ||
        s.draw.courts.some((id) => !courtIds.includes(id)) ||
        (!s.draw.manual &&
          (!Number.isInteger(s.draw.seed) ||
            s.draw.seed < 0 ||
            s.draw.seed > 4294967295)))
    )
      fail('Sorteo no válido.');
    if (s.rounds.length > s.roundCount) fail('Número de rondas no válido.');
    let live = 0;
    for (let i = 0; i < s.rounds.length; i++) {
      const r = s.rounds[i];
      if (
        r.number !== i + 1 ||
        !['pending', 'live', 'paused', 'done'].includes(r.status) ||
        !Array.isArray(r.matches) ||
        !Array.isArray(r.rest) ||
        !Array.isArray(r.eligible) ||
        r.eligible.some((id) => !ids.includes(id)) ||
        r.rest.some((id) => !r.eligible.includes(id))
      )
        fail('Ronda no válida.');
      if (['live', 'paused'].includes(r.status)) live++;
      const used = new Set(),
        usedC = new Set();
      for (const m of r.matches) {
        if (
          typeof m.id !== 'string' ||
          !Array.isArray(m.fixed) ||
          m.fixed.length !== 2 ||
          !Array.isArray(m.a) ||
          !Array.isArray(m.b) ||
          m.a.length !== 2 ||
          m.b.length !== 2 ||
          !courtIds.includes(m.court) ||
          usedC.has(m.court) ||
          !['pending', 'live', 'done', 'skipped'].includes(m.status)
        )
          fail('Partido inválido.');
        usedC.add(m.court);
        for (const id of [...m.a, ...m.b]) {
          if (!r.eligible.includes(id) || used.has(id))
            fail('Jugador duplicado o desconocido.');
          used.add(id);
        }
        if (!m.fixed.every((id) => [...m.a, ...m.b].includes(id)))
          fail('Roles de partido inválidos.');
        if (
          m.status === 'done' &&
          (!m.result ||
            JSON.stringify(scoreResult(s, m.result.sets)) !==
              JSON.stringify(m.result))
        )
          fail('Resultado inválido.');
      }
      if (
        r.rest.some((id) => used.has(id)) ||
        new Set(r.rest).size !== r.rest.length
      )
        fail('Descansos incorrectos.');
    }
    if (live > 1) fail('Más de una ronda activa.');
    s.nextPlayer = Math.max(0, ...ids) + 1;
    s.nextCourt = Math.max(0, ...courtIds) + 1;
    return copy(s);
  }
  function demo() {
    const s = fresh();
    s.name = 'Americano mixto · prueba 24';
    s.courts = range(6).map((i) => ({
      id: i + 1,
      name: 'Pista ' + (i + 1),
      active: true,
    }));
    s.nextCourt = 7;
    const A = [
      'Anto',
      'Regi',
      'Lorena',
      'Dani',
      'Erika',
      'Bea',
      'Sonsoles',
      'Sacha',
      'Tatiana',
      'Susana',
      'Liza',
      'Berto',
    ];
    const B = [
      'Santi',
      'Dima',
      'Nahuel',
      'Luca',
      'LuisF',
      'Daniel S',
      'Nelo',
      'Lubo',
      'Alex (18)',
      'Alex (23)',
      'Carlos',
      'Lix',
    ];
    for (const name of A)
      addPlayer(s, {
        name,
        gender: ['Dani', 'Sacha', 'Berto'].includes(name) ? 'm' : 'f',
        group: 'A',
        locked: true,
        arrival: name === 'Regi' ? '10:30' : '',
      });
    for (const name of B)
      addPlayer(s, {
        name,
        gender: name === 'Lix' ? '?' : 'm',
        group: 'B',
        locked: true,
      });
    s.allowExceptions = false;
    s.step = 1;
    return s;
  }
  return {
    VERSION,
    SCHEMA,
    fresh,
    seed,
    addPlayer,
    audit,
    drawGroups,
    confirmDraw,
    generate,
    validateRound,
    history,
    compat,
    rank,
    scoreResult,
    startRound,
    pauseRound,
    saveResult,
    finishRound,
    backup,
    restore,
    demo,
    key,
    copy,
    assign,
    available,
  };
});
