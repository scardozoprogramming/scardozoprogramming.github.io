const {test}=require('node:test');
const assert=require('node:assert/strict');
const C=require('../site/league-core.js');
const club=(id,reserve=true)=>({id,name:'Club '+id,pairs:Array.from({length:reserve?4:3},(_,i)=>[id+(i+1)+'a',id+(i+1)+'b'])});
const encounter=()=>C.createEncounter(club('A'),club('B'));
function winSet(e,side){const s=C.activeSet(e);while(s.winner===null)C.point(e,side);}
function winMatch(e,side){winSet(e,side);C.nextSet(e);winSet(e,side);}
function teamEncounter(){const e=encounter();for(let i=0;i<3;i++){winMatch(e,0);C.nextMatch(e);}return e;}
const database=e=>({version:1,clubs:e.clubs,encounters:[e],active:e.id});
test('seven matches use the exact proposed pair order, with teams fourth',()=>{
 const e=encounter();assert.equal(e.matches.length,7);
 const pairs=[[0,0],[1,1],[2,2],null,[0,1],[1,2],[2,0]];
 e.matches.forEach((m,i)=>{assert.equal(m.team,i===3);assert.deepEqual(m.sets.map(s=>s.target),[21,21,15]);m.sets.forEach((s,j)=>assert.deepEqual(s.lineups,[e.clubs[0].pairs[pairs[i]?pairs[i][0]:j],e.clubs[1].pairs[pairs[i]?pairs[i][1]:j]]));});
});
test('clubs require three distinct starting pairs and allow one optional reserve',()=>{
 assert.equal(C.validateClub(club('A',false)).pairs.length,3);assert.equal(C.validateClub(club('A')).pairs.length,4);
 const a=club('A');a.pairs[1][0]=' A1a ';assert.throws(()=>C.validateClub(a),/dos plazas/);
 assert.throws(()=>C.validateClub({name:'A',pairs:[['1','2']]}),/tres parejas/);assert.throws(()=>C.createEncounter(club('A'),club('A')),/distintos/);
});
test('a 2–0 match stops automatically and never starts set three',()=>{
 const e=encounter();winMatch(e,0);assert.equal(C.activeMatch(e).winner,0);assert.deepEqual(C.matchWins(C.activeMatch(e)),[2,0]);assert.deepEqual(C.activeMatch(e).sets[2].score,[0,0]);assert.throws(()=>C.nextSet(e),/terminado/);assert.throws(()=>C.point(e,1),/terminó/);
});
test('team third pair only plays at 1–1 and the deciding set is to 15',()=>{
 const e=teamEncounter();winSet(e,0);C.nextSet(e);winSet(e,1);C.nextSet(e);
 assert.equal(C.activeSet(e).target,15);assert.deepEqual(C.activeSet(e).lineups[0],club('A').pairs[2]);winSet(e,1);assert.equal(C.activeMatch(e).winner,1);assert.deepEqual(C.matchWins(C.activeMatch(e)),[1,2]);
 const clean=teamEncounter();winMatch(clean,0);assert.deepEqual(C.activeMatch(clean).sets[2].score,[0,0]);assert.throws(()=>C.nextSet(clean));
});
test('every set needs a two point lead, including the deciding set',()=>{
 const e=encounter();for(let i=0;i<20;i++){C.point(e,0);C.point(e,1);}C.point(e,0);assert.equal(C.activeSet(e).winner,null);C.point(e,1);C.point(e,0);C.point(e,0);assert.equal(C.activeSet(e).winner,0);assert.deepEqual(C.activeSet(e).score,[23,21]);
 assert.equal(C.setWinner({score:[15,14],target:15}),null);assert.equal(C.setWinner({score:[17,15],target:15}),0);
});
test('side changes remain pending until confirmed at every seven total points',()=>{
 const e=encounter();for(let i=0;i<6;i++)C.point(e,0);assert.equal(C.pendingChange(C.activeSet(e)),null);C.point(e,1);C.point(e,0);assert.equal(C.pendingChange(C.activeSet(e)),7);C.confirmChange(e);assert.deepEqual(C.activeSet(e).confirmed,[7]);for(let i=0;i<6;i++)C.point(e,1);assert.equal(C.pendingChange(C.activeSet(e)),14);C.confirmChange(e);C.point(e,1,-1);assert.deepEqual(C.activeSet(e).confirmed,[7]);
});
test('deciding-set changes occur every five and confirmations reset for each set',()=>{
 const e=encounter();winSet(e,0);C.nextSet(e);assert.deepEqual(C.activeSet(e).confirmed,[]);winSet(e,1);C.nextSet(e);for(let i=0;i<5;i++)C.point(e,0);assert.equal(C.pendingChange(C.activeSet(e)),5);C.confirmChange(e);assert.deepEqual(C.activeSet(e).confirmed,[5]);
});
test('substitutions preserve past sets, announce participants and propagate in ordinary matches',()=>{
 const e=encounter();winSet(e,0);C.nextSet(e);C.point(e,1);const past=C.copy(C.activeMatch(e).sets[0].lineups);const log=C.substitute(e,0,0,'A4a');
 assert.deepEqual(C.activeMatch(e).sets[0].lineups,past);assert.deepEqual(C.activeSet(e).lineups[0],['A4a','A1b']);assert.deepEqual(C.activeMatch(e).sets[2].lineups[0],['A4a','A1b']);assert.equal(log.type,'substitution');assert.equal(log.match,1);assert.equal(log.set,2);assert.match(log.text,/A4a/);assert.match(log.text,/0–1/);assert(Number.isFinite(Date.parse(log.at)));
 C.substitute(e,1,0,'',3);assert.deepEqual(C.activeSet(e).lineups[1],club('B').pairs[3]);assert.throws(()=>C.substitute(e,0,0,'A1b'),/ambas plazas/);assert.throws(()=>C.substitute(e,0,0,'Unknown'),/plantilla/);
});
test('team reserve substitution affects only its set and rejects another assigned titular pair',()=>{
 const e=teamEncounter();C.substitute(e,0,0,'',3);assert.deepEqual(C.activeSet(e).lineups[0],club('A').pairs[3]);assert.deepEqual(C.activeMatch(e).sets[1].lineups[0],club('A').pairs[1]);assert.throws(()=>C.substitute(e,0,0,'',1),/otro set/);winSet(e,0);C.nextSet(e);assert.throws(()=>C.substitute(e,0,0,'',3),/solo puede/);
});
test('pair crossings can be edited before play and are locked after the first point',()=>{
 const e=encounter();C.configurePair(e,0,1,2);assert.deepEqual(C.activeSet(e).lineups[1],club('B').pairs[2]);C.point(e,0);assert.throws(()=>C.configurePair(e,0,1,0),/empezado/);assert.throws(()=>C.configurePair(e,3,1,0),/una por set/);
});
test('all seven matches must finish even after one club secures four wins',()=>{
 const e=encounter();for(let i=0;i<7;i++){assert.equal(e.currentMatch,i);winMatch(e,i<4?0:1);if(i===3)assert.equal(C.summary(e).complete,false);if(i<6)C.nextMatch(e);}assert.deepEqual(C.summary(e),{wins:[4,3],complete:true,winner:0});assert.throws(()=>C.nextMatch(e),/último/);assert.doesNotThrow(()=>C.validateDatabase(database(e)));
});
test('backup validation accepts a live or finished encounter and rejects malformed data',()=>{
 const e=encounter();C.point(e,0);C.substitute(e,0,0,'A4a');const value=database(e);assert.deepEqual(C.validateDatabase(value),value);
 for(const corrupt of [v=>v.encounters[0].currentMatch=99,v=>v.encounters[0].matches[0].sets[0].score=[-1,0],v=>v.encounters[0].matches[0].sets[0].winner=0,v=>v.encounters[0].matches[0].sets[0].lineups[0]=['intruder','A1b'],v=>v.active='absent',v=>v.encounters[0].log=null,v=>v.encounters[0].matches[0].sets[0].confirmed=[14]]){const broken=C.copy(value);corrupt(broken);assert.throws(()=>C.validateDatabase(broken));}
});

test('statistics include wins, losses, sets and points for both clubs without counting unplayed sets',()=>{
 const e=encounter();function score(a,b){for(let i=0;i<Math.min(a,b);i++){C.point(e,0);C.point(e,1);}for(let i=Math.min(a,b);i<a;i++)C.point(e,0);for(let i=Math.min(a,b);i<b;i++)C.point(e,1);}
 score(21,19);C.nextSet(e);score(18,21);C.nextSet(e);score(15,13);
 assert.deepEqual(C.statistics(e,0),{played:1,wins:1,losses:0,setsFor:2,setsAgainst:1,pointsFor:54,pointsAgainst:53});
 assert.deepEqual(C.statistics(e,1),{played:1,wins:0,losses:1,setsFor:1,setsAgainst:2,pointsFor:53,pointsAgainst:54});
 C.nextMatch(e);C.point(e,1);C.point(e,1);C.point(e,0);const stats=C.statistics(e,0);assert.equal(stats.played,1);assert.equal(stats.losses,0);assert.equal(stats.pointsFor,55);assert.equal(stats.pointsAgainst,55);assert.equal(stats.setsFor+stats.setsAgainst,3);
});
test('statistics of a complete seven-match jornada mirror the opponent and survive backup restore',()=>{
 const e=encounter();for(let i=0;i<7;i++){winMatch(e,i<4?0:1);if(i<6)C.nextMatch(e);}const db=C.validateDatabase(database(e));const a=C.statistics(db.encounters[0],0),b=C.statistics(db.encounters[0],1);
 assert.equal(a.played,7);assert.equal(a.wins,4);assert.equal(a.losses,3);assert.equal(a.setsFor,8);assert.equal(a.setsAgainst,6);assert.equal(a.pointsFor,168);assert.equal(a.pointsAgainst,126);assert.equal(a.wins,b.losses);assert.equal(a.setsFor,b.setsAgainst);assert.equal(a.pointsFor,b.pointsAgainst);assert.equal(a.pointsAgainst,b.pointsFor);
});

test('two matches keep independent scores, active sets and side changes when switching',()=>{
 const e=encounter();C.point(e,0);C.selectMatch(e,1);for(let i=0;i<7;i++)C.point(e,1);C.confirmChange(e);C.selectMatch(e,0);assert.deepEqual(C.activeSet(e).score,[1,0]);assert.deepEqual(C.activeSet(e).confirmed,[]);C.selectMatch(e,1);assert.deepEqual(C.activeSet(e).score,[0,7]);assert.deepEqual(C.activeSet(e).confirmed,[7]);C.nextMatch(e);assert.equal(e.currentMatch,2);assert.equal(e.matches[1].winner,null);assert.throws(()=>C.selectMatch(e,7));assert.doesNotThrow(()=>C.validateDatabase(database(e)));
});
test('out-of-order manual results and simultaneous live scores survive backup restore',()=>{
 const e=encounter();C.recordScores(e,6,[[21,18],[21,16],null]);C.recordScores(e,1,[[21,17],[12,9],null]);C.recordScores(e,0,[[6,4],null,null]);assert.equal(e.currentMatch,0);assert.equal(e.matches[6].winner,0);assert.equal(e.matches[1].currentSet,1);assert.deepEqual(C.summary(e).wins,[1,0]);const restored=C.validateDatabase(database(e)).encounters[0];assert.deepEqual(restored,e);assert.deepEqual(C.statistics(e,0),{played:1,wins:1,losses:0,setsFor:3,setsAgainst:0,pointsFor:81,pointsAgainst:64});
});
test('direct set entry accepts live scores, closes two sets and uses a 15-point decider',()=>{
 const e=encounter();C.recordScores(e,3,[[21,19],[18,21],[14,14]]);const m=e.matches[3];assert.equal(m.currentSet,2);assert.equal(m.winner,null);assert.deepEqual(m.sets[2].lineups[0],club('A').pairs[2]);C.recordScores(e,3,[[21,19],[18,21],[16,14]]);assert.equal(e.matches[3].winner,0);assert.equal(C.statistics(e,0).played,1);assert.doesNotThrow(()=>C.validateDatabase(database(e)));
});
test('manual entry rejects impossible final scores, noninteger scores, skipped sets and a third after 2–0 atomically',()=>{
 const e=encounter();C.recordScores(e,0,[[12,9],null,null]);const before=C.copy(e);
 for(const scores of [[[22,19],null,null],[[25,0],null,null],[[21,18],[21,15],[15,9]],[[12,9],[3,4],null],[null,[21,18],null],[[1.5,0],null,null],[[-1,0],null,null],[[1,Infinity],null,null],[[21,18],null,[15,13]]]){assert.throws(()=>C.recordScores(e,0,scores));assert.deepEqual(e,before);}
 assert.throws(()=>C.recordScores(e,-1,[null,null,null]));C.recordScores(e,0,[[24,22],[21,19],null]);assert.equal(e.matches[0].winner,0);
});
test('editing a completed result recalculates statistics without changing another match and records an audit event',()=>{
 const e=encounter();C.recordScores(e,0,[[21,18],[21,16],null]);C.recordScores(e,1,[[12,9],null,null]);const other=C.copy(e.matches[1]);C.selectMatch(e,6);C.recordScores(e,0,[[18,21],[16,21],null]);assert.equal(e.currentMatch,6);assert.deepEqual(e.matches[1],other);assert.deepEqual(C.summary(e).wins,[0,1]);assert.equal(C.statistics(e,0).losses,1);assert.equal(C.statistics(e,0).setsFor,0);assert.equal(e.log[0].match,1);assert.match(e.log[0].text,/Antes: S1 21–18/);assert.match(e.log[0].text,/Ahora: S1 18–21/);assert.doesNotThrow(()=>C.validateDatabase(database(e)));
 C.recordScores(e,0,[null,null,null]);assert.equal(C.statistics(e,0).played,0);assert.equal(C.statistics(e,0).pointsFor,12);assert.equal(e.matches[0].currentSet,0);assert.equal(e.log.length,4);
});
test('correcting a finished deciding match to 2–0 requires explicitly clearing its third set',()=>{
 const e=encounter();C.recordScores(e,0,[[21,17],[19,21],[15,12]]);const before=C.copy(e);assert.throws(()=>C.recordScores(e,0,[[21,17],[21,19],[15,12]]),/no se disputa/);assert.deepEqual(e,before);C.recordScores(e,0,[[21,17],[21,19],null]);assert.equal(e.matches[0].currentSet,1);assert.deepEqual(C.matchWins(e.matches[0]),[2,0]);assert.equal(C.statistics(e,0).pointsFor,42);assert.doesNotThrow(()=>C.validateDatabase(database(e)));
});
test('direct live-score corrections retain only applicable confirmed side changes',()=>{
 const e=encounter();C.recordScores(e,1,[[8,7],null,null]);C.selectMatch(e,1);C.confirmChange(e);C.confirmChange(e);assert.deepEqual(C.activeSet(e).confirmed,[7,14]);C.recordScores(e,1,[[4,4],null,null]);assert.deepEqual(C.activeSet(e).confirmed,[7]);C.recordScores(e,1,[[2,2],null,null]);assert.deepEqual(C.activeSet(e).confirmed,[]);
});
test('backup validation rejects a third set after a 2–0 victory',()=>{
 const e=encounter();C.recordScores(e,0,[[21,18],[21,17],null]);e.matches[0].currentSet=2;e.matches[0].sets[2].score=[1,0];assert.throws(()=>C.validateDatabase(database(e)));
});

test('team pairs can be reordered independently without changing rosters, scores or other matches',()=>{
 const e=encounter(),before=C.copy(e);const entry=C.moveTeamPair(e,0,2,0);assert.equal(e.currentMatch,0);assert.deepEqual(e.matches[3].sets.map(s=>s.lineups[0]),[club('A').pairs[2],club('A').pairs[0],club('A').pairs[1]]);assert.deepEqual(e.matches[3].sets.map(s=>s.lineups[1]),club('B').pairs.slice(0,3));assert.deepEqual(e.clubs,before.clubs);for(let i=0;i<7;i++)if(i!==3)assert.deepEqual(e.matches[i],before.matches[i]);assert.equal(entry.type,'lineup');assert.equal(entry.match,4);assert.equal(entry.set,1);assert.match(entry.text,/Antes: Set 1: A1a/);assert.match(entry.text,/Ahora: Set 1: A3a/);assert.doesNotThrow(()=>C.validateDatabase(database(e)));
});
test('all six pair orders are available independently to both teams and survive backup restore',()=>{
 const permutations=[[0,1,2],[0,2,1],[1,0,2],[1,2,0],[2,0,1],[2,1,0]];
 for(const a of permutations)for(const b of permutations){const e=encounter();for(const [side,order] of [[0,a],[1,b]])for(let slot=0;slot<3;slot++){const desired=e.clubs[side].pairs[order[slot]],from=e.matches[3].sets.findIndex(s=>s.lineups[side][0]===desired[0]);if(from!==slot)C.moveTeamPair(e,side,from,slot);}const restored=C.validateDatabase(database(e)).encounters[0];assert.deepEqual(restored.matches[3].sets.map(s=>s.lineups[0]),a.map(i=>club('A').pairs[i]));assert.deepEqual(restored.matches[3].sets.map(s=>s.lineups[1]),b.map(i=>club('B').pairs[i]));}
});
test('a started set locks its lineup while the two pending sets can exchange pairs',()=>{
 const e=encounter();C.selectMatch(e,3);C.point(e,0);const first=C.copy(C.activeSet(e));const before=C.copy(e);assert(C.teamSetLocked(C.activeMatch(e),0));assert.throws(()=>C.moveTeamPair(e,0,0,1),/aún no han empezado/);assert.throws(()=>C.moveTeamPair(e,0,2,0),/aún no han empezado/);assert.deepEqual(e,before);C.moveTeamPair(e,0,2,1);assert.deepEqual(C.activeSet(e),first);assert.deepEqual(C.activeMatch(e).sets[1].lineups[0],club('A').pairs[2]);assert.deepEqual(C.activeMatch(e).sets[2].lineups[0],club('A').pairs[1]);
 winSet(e,0);C.nextSet(e);C.point(e,1);assert.throws(()=>C.moveTeamPair(e,0,1,2),/aún no han empezado/);assert.doesNotThrow(()=>C.validateDatabase(database(e)));
});
test('finished sets and a completed 2–0 team match never have their pair order rewritten',()=>{
 const e=encounter();C.selectMatch(e,3);winSet(e,0);const first=C.copy(C.activeSet(e));C.moveTeamPair(e,1,1,2);assert.deepEqual(C.activeSet(e),first);C.nextSet(e);winSet(e,0);const before=C.copy(e);assert.throws(()=>C.moveTeamPair(e,0,1,2),/aún no han empezado/);assert.deepEqual(e,before);assert.equal(C.activeMatch(e).winner,0);
});
test('the team deciding set uses the configured third pair and retains that history after completion',()=>{
 const e=encounter();C.moveTeamPair(e,0,2,0);C.moveTeamPair(e,1,0,2);C.recordScores(e,3,[[21,18],[18,21],[14,14]]);C.selectMatch(e,3);assert.deepEqual(C.activeSet(e).lineups,[club('A').pairs[1],club('B').pairs[0]]);const before=C.copy(e);assert.throws(()=>C.moveTeamPair(e,0,2,1));assert.deepEqual(e,before);C.recordScores(e,3,[[21,18],[18,21],[16,14]]);assert.equal(C.activeMatch(e).winner,0);assert.deepEqual(C.validateDatabase(database(e)).encounters[0].matches[3].sets[2].lineups,[club('A').pairs[1],club('B').pairs[0]]);
});
test('pending order changes preserve substitutions already recorded in the active set',()=>{
 const e=encounter();C.moveTeamPair(e,0,2,0);C.selectMatch(e,3);C.point(e,0);C.substitute(e,0,0,'A4a');const active=C.copy(C.activeSet(e)),beforeScores=C.statistics(e,0);C.moveTeamPair(e,0,2,1);assert.deepEqual(C.activeSet(e),active);assert.deepEqual(C.statistics(e,0),beforeScores);assert(e.log.some(l=>l.type==='substitution'));assert.doesNotThrow(()=>C.validateDatabase(database(e)));
});
test('team reordering rejects invalid positions and backup validation rejects repeated players',()=>{
 const e=encounter(),before=C.copy(e);for(const args of [[-1,0,1],[2,0,1],[0,-1,1],[0,3,1],[0,0,0],[0,0,1.5]]){assert.throws(()=>C.moveTeamPair(e,...args));assert.deepEqual(e,before);}const bad=C.copy(e);bad.matches[3].sets[2].lineups[0]=C.copy(bad.matches[3].sets[0].lineups[0]);assert.throws(()=>C.validateDatabase(database(bad)));
});
