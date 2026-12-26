const test = require('node:test'),
  assert = require('node:assert/strict'),
  fs = require('node:fs'),
  vm = require('node:vm'),
  path = require('node:path');
const C = require('../site/americano/rotacion/core.js');
const make = (n, c, rounds = n / 2) => {
  const s = C.fresh();
  s.roundCount = rounds;
  s.courts = Array.from({ length: c }, (_, i) => ({
    id: i + 1,
    name: 'Pista ' + (i + 1),
    active: true,
  }));
  s.nextCourt = c + 1;
  for (let i = 0; i < n; i++)
    C.addPlayer(s, {
      name: 'Jugador ' + i,
      gender: i < Math.floor(n / 2) ? 'f' : 'm',
    });
  return s;
};
const schedule = (n, c, r = n / 2) => {
  const s = make(n, c, r);
  C.drawGroups(s, 1234567);
  C.confirmDraw(s);
  C.generate(s);
  return s;
};
const finish = (s, r) => {
  C.startRound(s, r, 100000000 + r.number * 1000000);
  for (const m of r.matches)
    C.saveResult(s, r, m, [[21, 17]], 100000000 + r.number * 1000000 + 1000);
  C.finishRound(s, r);
};
test('real case has 72 matches and all 144 unique partnerships in two laps', () => {
  const s = C.demo();
  assert.throws(() => C.drawGroups(s, 123), /género pendiente/);
  s.players.at(-1).gender = 'm';
  C.drawGroups(s, 123);
  C.confirmDraw(s);
  C.generate(s);
  assert.equal(s.rounds.length, 12);
  assert.equal(s.rounds.flatMap((r) => r.matches).length, 72);
  const pairs = s.rounds.flatMap((r) =>
    r.matches.flatMap((m) => [C.key(...m.a), C.key(...m.b)]),
  );
  assert.equal(new Set(pairs).size, 144);
  const stats = C.history(s, s.rounds, true);
  for (const p of stats.map.values()) {
    assert.equal(p.played, 12);
    assert.equal(p.partners.size, 12);
    assert.equal(p.rests, 0);
  }
  assert.notEqual(s.players[20].id, s.players[21].id);
});
test('strict rotators advance one physical court, wrap and switch position after a lap; fixed remain', () => {
  const s = schedule(24, 6, 12),
    cs = s.draw.courts;
  for (let i = 0; i < 11; i++) {
    const a = s.rounds[i],
      b = s.rounds[i + 1];
    for (const m of a.matches) {
      for (const id of m.fixed)
        assert.equal(
          b.matches.find((x) => x.fixed.includes(id)).court,
          m.court,
        );
      for (const id of [m.a[1], m.b[1]]) {
        const next = b.matches.find((x) => [...x.a, ...x.b].includes(id));
        assert.equal(next.court, cs[(cs.indexOf(m.court) + 1) % 6]);
        if (i === 5) assert.equal(m.a[1] === id, next.b[1] === id);
        else assert.equal(m.a[1] === id, next.a[1] === id);
      }
    }
  }
});
for (const [n, c, rest] of [
  [8, 2, 0],
  [12, 3, 0],
  [16, 4, 0],
  [20, 5, 0],
  [24, 6, 0],
  [24, 5, 4],
  [24, 4, 8],
  [28, 6, 4],
  [32, 8, 0],
])
  test(
    n +
      ' jugadores ' +
      c +
      ' pistas: capacidad, grupos, descansos y no duplicados',
    () => {
      const rounds = Math.ceil(n / 2),
        s = schedule(n, c, rounds),
        groups = new Map(s.players.map((p) => [p.id, p.group]));
      for (const r of s.rounds) {
        assert.equal(r.matches.length, c);
        assert.equal(r.rest.length, rest);
        assert.equal(
          r.rest.filter((id) => groups.get(id) === 'A').length,
          rest / 2,
        );
        assert.deepEqual(
          C.validateRound(
            r,
            groups,
            s.courts.map((c) => c.id),
            r.eligible,
          ),
          r.rest,
        );
        assert.equal(r.repeats, 0);
      }
      const stats = [...C.history(s, s.rounds, true).map.values()];
      assert(
        Math.max(...stats.map((p) => p.played)) -
          Math.min(...stats.map((p) => p.played)) <=
          1,
      );
      for (let i = 1; i < s.rounds.length; i++)
        assert.equal(
          s.rounds[i].rest.filter((x) => s.rounds[i - 1].rest.includes(x))
            .length,
          0,
        );
    },
  );
test('deterministic and seeded; locked players remain assigned', () => {
  const a = make(24, 6),
    b = C.copy(a);
  a.players[13].locked = true;
  a.players[13].group = 'A';
  a.players[11].gender = 'm';
  b.players[13].locked = true;
  b.players[13].group = 'A';
  b.players[11].gender = 'm';
  const da = C.drawGroups(a, 22),
    db = C.drawGroups(b, 22);
  assert.deepEqual([da.A, da.B, da.courts], [db.A, db.B, db.courts]);
  assert(da.A.includes(14));
});
test('odd count warns; manual exception creates valid rounds', () => {
  const s = make(9, 2, 7);
  assert.throws(() => C.drawGroups(s, 4), /impares/);
  s.allowExceptions = true;
  C.drawGroups(s, 4);
  C.confirmDraw(s);
  C.generate(s);
  for (const r of s.rounds) {
    assert.equal(r.rest.length, 1);
    assert.equal(r.matches.length, 2);
  }
});
test('cannot fill groups under normal rules when women exceed capacity; reserve excludes gender pending', () => {
  const s = make(8, 2);
  s.players[4].gender = 'f';
  assert.throws(() => C.drawGroups(s, 4));
  const t = make(8, 2);
  C.addPlayer(t, { name: 'Reserva', gender: '?', status: 'reserve' });
  C.drawGroups(t, 4);
  C.confirmDraw(t);
  assert.equal(t.draw.A.length + t.draw.B.length, 8);
});
test('duplicate names get distinct IDs, planned absence, late return, court loss, new entry preserve played rounds', () => {
  const s = schedule(24, 6, 12);
  finish(s, s.rounds[0]);
  const frozen = JSON.stringify(s.rounds[0]);
  s.players[1].status = 'absent';
  s.players[2].status = 'withdrawn';
  s.courts[0].active = false;
  const p = C.addPlayer(s, {
    name: s.players[0].name,
    gender: 'm',
    group: 'B',
  });
  assert.notEqual(p.id, s.players[0].id);
  C.generate(s);
  assert.equal(JSON.stringify(s.rounds[0]), frozen);
  assert(s.rounds[1].matches.length <= 5);
  assert(!s.rounds[1].eligible.includes(2));
  assert(!s.rounds[1].eligible.includes(3));
  assert(s.rounds[1].eligible.includes(p.id));
  s.players[1].status = 'present';
  C.generate(s);
  assert(s.rounds[1].eligible.includes(2));
  assert.equal(JSON.stringify(s.rounds[0]), frozen);
});
test('active round is immutable when incidents trigger regeneration', () => {
  const s = schedule(24, 6, 12);
  C.startRound(s, s.rounds[0]);
  const old = JSON.stringify(s.rounds[0]);
  s.courts[0].active = false;
  C.generate(s);
  assert.equal(JSON.stringify(s.rounds[0]), old);
  assert.equal(s.rounds[1].matches.length, 5);
});
test('rotating group roles may be inverted', () => {
  const s = make(12, 3, 6);
  s.fixedGroup = 'B';
  C.drawGroups(s, 44);
  C.confirmDraw(s);
  C.generate(s);
  assert(
    s.rounds.every((r) =>
      r.matches.every((m) =>
        m.fixed.every((id) => s.players.find((p) => p.id === id).group === 'B'),
      ),
    ),
  );
});
test('round lifecycle requires result or explicit skip; timer pause/resume uses elapsed timestamps', () => {
  const s = schedule(8, 2, 4),
    r = s.rounds[0];
  assert.throws(() => C.startRound(s, s.rounds[1]));
  C.startRound(s, r, 100000);
  C.pauseRound(r, 160000);
  assert.equal(r.remaining, (s.duration - 1) * 60000);
  C.pauseRound(r, 200000);
  assert.equal(r.deadline, 200000 + (s.duration - 1) * 60000);
  C.saveResult(s, r, r.matches[0], [[12, 12]], 250000);
  assert.throws(() => C.finishRound(s, r));
  C.finishRound(s, r, true, 260000);
  assert.equal(r.matches[1].status, 'skipped');
  assert.equal(C.rank(s).filter((p) => p.played).length, 4);
  C.startRound(s, s.rounds[1]);
});
test('scoring modes and individual rank, exact ties and normalized diff', () => {
  const s = schedule(8, 2, 4),
    r = s.rounds[0];
  finish(s, r);
  let v = C.rank(s);
  assert.equal(v.filter((p) => p.position === 1).length, 4);
  assert.equal(v[0].wins, 1);
  assert.equal(v[0].pf, 21);
  assert.equal(v[0].avg, 4);
  assert.equal(C.history(s).pairs.size, 4);
  assert(C.compat([...C.history(s).pairs.values()][0]) >= 5);
  s.scoring = '15';
  assert.throws(() => C.scoreResult(s, [[14, 13]]));
  assert.throws(() => C.scoreResult(s, [[15, 14]]));
  assert.equal(C.scoreResult(s, [[16, 14]]).winner, 'a');
  s.winByTwo = false;
  assert.equal(C.scoreResult(s, [[15, 14]]).winner, 'a');
  s.scoring = '21';
  assert.throws(() => C.scoreResult(s, [[21, 21]]));
  s.scoring = 'custom';
  s.target = 11;
  assert.equal(C.scoreResult(s, [[10, 11]]).winner, 'b');
  s.scoring = 'sets';
  assert.equal(
    C.scoreResult(s, [
      [21, 18],
      [17, 21],
      [15, 10],
    ]).winner,
    'a',
  );
  assert.throws(() =>
    C.scoreResult(s, [
      [21, 18],
      [21, 16],
      [15, 10],
    ]),
  );
  assert.throws(() =>
    C.scoreResult(s, [
      [21, 18],
      [17, 21],
      [14, 10],
    ]),
  );
});
test('JSON backup preserves session; invalid data and duplicate assignments rejected', () => {
  const s = schedule(8, 2, 4);
  finish(s, s.rounds[0]);
  const backup = C.backup(s);
  assert.deepEqual(C.restore(JSON.parse(JSON.stringify(backup))), s);
  const bad = C.copy(backup);
  bad.data.rounds[0].matches[1].a[0] = bad.data.rounds[0].matches[0].a[0];
  assert.throws(() => C.restore(bad));
  assert.throws(() =>
    C.restore({ schema: 'americano-open-play-backup', data: s }),
  );
});
test('hundreds of participants are supported without hard-coded court limit', () => {
  const s = schedule(200, 40, 12);
  assert.equal(s.rounds.flatMap((r) => r.matches).length, 480);
  assert(s.rounds.every((r) => r.rest.length === 40));
});
test('new generic XLSX export retains schema ordering and workbook entries', () => {
  require('../site/americano/assets/xlsx-export.js');
  const bytes = Buffer.from(
    global.AmericanoExcel.buildSheets([
      {
        title: 'Resultados',
        headers: ['Nombre', 'Puntos'],
        rows: [['Álex & <jugador>', 21]],
      },
    ]),
  );
  assert.equal(bytes.subarray(0, 2).toString(), 'PK');
  assert(
    bytes.indexOf(Buffer.from('<autoFilter')) <
      bytes.indexOf(Buffer.from('<mergeCells')),
  );
  assert(bytes.includes(Buffer.from('Álex &amp; &lt;jugador&gt;')));
});
