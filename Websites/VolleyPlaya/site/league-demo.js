/* Fictional practice data, generated through the same scoring rules as a real league. */
(function (root, factory) {
  if (typeof module === 'object' && module.exports) module.exports = factory(require('./league-core.js'));
  else root.BeachLeagueDemo = factory(root.BeachLeague);
})(typeof window === 'undefined' ? globalThis : window, function (C) {
  'use strict';

  function playSet(encounter, home, away) {
    function point(side) {
      C.point(encounter, side);
      if (C.pendingChange(C.activeSet(encounter)) !== null) C.confirmChange(encounter);
    }
    const shared = Math.min(home, away);
    for (let i = 0; i < shared; i++) { point(0); point(1); }
    for (let i = shared; i < home; i++) point(0);
    for (let i = shared; i < away; i++) point(1);
  }

  function playMatch(encounter, winner, decidingSet) {
    playSet(encounter, 21, 17);
    C.nextSet(encounter);
    if (winner === 1 || decidingSet) {
      playSet(encounter, 18, 21);
      C.nextSet(encounter);
      playSet(encounter, winner === 0 ? 15 : 12, winner === 0 ? 13 : 15);
    } else playSet(encounter, 21, 19);
  }

  function complete(encounter) {
    for (let i = 0; i < 7; i++) {
      playMatch(encounter, [0, 1, 0, 1, 0, 1, 0][i], i % 2 === 0);
      if (i < 6) C.nextMatch(encounter);
    }
  }

  function create(scenario = 'inicio') {
    if (!['inicio', 'paralelo', 'equipos', 'final'].includes(scenario)) throw Error('Ejemplo de prueba no válido.');
    const names = [
      ['Arena Azul', ['Alba', 'Bruno', 'Carla', 'Diego', 'Elena', 'Fabio', 'Gala', 'Hugo']],
      ['Sol Dorado', ['Inés', 'Joel', 'Kira', 'Leo', 'Mara', 'Nico', 'Olga', 'Pablo']],
      ['Brisa Marina', ['Raquel', 'Sergio', 'Tania', 'Unai', 'Vera', 'Yago']],
      ['Costa Coral', ['Ana', 'Biel', 'Celia', 'Dani', 'Eva', 'Fede']]
    ];
    const clubs = names.map(([name, players], i) => C.validateClub({
      id: 'demo-club-' + i, name,
      pairs: Array.from({length: players.length / 2}, (_, j) => players.slice(j * 2, j * 2 + 2))
    }));
    const finished = C.createEncounter(clubs[2], clubs[3]);
    complete(finished);
    const active = C.createEncounter(clubs[0], clubs[1]);
    if (scenario === 'inicio') {
      for (let i = 0; i < 6; i++) C.point(active, 0);
    } else if (scenario === 'paralelo') {
      C.recordScores(active, 0, [[6, 4], null, null]);
      C.recordScores(active, 1, [[12, 9], null, null]);
    } else if (scenario === 'equipos') {
      for (let i = 0; i < 3; i++) { playMatch(active, i % 2, false); C.nextMatch(active); }
      playSet(active, 21, 17);
      C.nextSet(active);
      playSet(active, 18, 21);
      C.nextSet(active);
      for (let i = 0; i < 4; i++) { C.point(active, 0); C.point(active, 1); }
      C.point(active, 1);
      C.confirmChange(active);
    } else complete(active);
    return C.validateDatabase({version: 1, clubs, encounters: [finished, active], active: active.id});
  }

  return {create};
});
