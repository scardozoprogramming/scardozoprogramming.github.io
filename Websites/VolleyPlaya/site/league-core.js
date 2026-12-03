/* Custom local/regional league rules configured by the organizer. */
(function(root,factory){const api=factory();if(typeof module==='object'&&module.exports)module.exports=api;else root.BeachLeague=api;})(typeof window==='undefined'?globalThis:window,function(){
'use strict';
const copy=value=>JSON.parse(JSON.stringify(value));
function validateClub(club){
 if(!club||typeof club.name!=='string'||!club.name.trim())throw Error('Escribe el nombre del equipo.');
 if(!Array.isArray(club.pairs)||![3,4].includes(club.pairs.length))throw Error('Registra tres parejas titulares y, si quieres, una suplente.');
 const names=club.pairs.flat();
 if(club.pairs.some(p=>!Array.isArray(p)||p.length!==2)||names.some(n=>typeof n!=='string'||!n.trim()))throw Error('Cada pareja necesita dos nombres.');
 if(new Set(names.map(n=>n.trim().toLocaleLowerCase())).size!==names.length)throw Error('Una persona no puede ocupar dos plazas en el mismo equipo.');
 return {id:club.id,name:club.name.trim(),pairs:club.pairs.map(p=>p.map(n=>n.trim()))};
}
const fixturePairs=[[0,0],[1,1],[2,2],null,[0,1],[1,2],[2,0]];
function createEncounter(a,b,kind='local'){
 a=validateClub(a);b=validateClub(b);if(a.id===b.id)throw Error('Selecciona dos equipos distintos.');
 return {id:'encounter-'+Date.now()+'-'+Math.random().toString(36).slice(2,9),kind,clubs:[copy(a),copy(b)],currentMatch:0,log:[],matches:fixturePairs.map((pair,i)=>({id:i,team:i===3,sets:[21,21,15].map((target,s)=>({target,score:[0,0],confirmed:[],winner:null,lineups:[copy(a.pairs[pair?pair[0]:s]),copy(b.pairs[pair?pair[1]:s])]})),currentSet:0,winner:null}))};
}
function activeMatch(e){return e.matches[e.currentMatch];}
function activeSet(e){const m=activeMatch(e);return m.sets[m.currentSet];}
function setWinner(set){const[a,b]=set.score;return Math.max(a,b)>=set.target&&Math.abs(a-b)>=2?(a>b?0:1):null;}
function matchWins(m){return [0,1].map(side=>m.sets.filter(s=>s.winner===side).length);}
function pendingChange(set){if(set.winner!==null)return null;const total=set.score[0]+set.score[1],interval=set.target===15?5:7;for(let t=interval;t<=total;t+=interval)if(!set.confirmed.includes(t))return t;return null;}
function log(e,text,type='score',matchIndex=e.currentMatch,setIndex=e.matches[matchIndex].currentSet){e.log.unshift({at:new Date().toISOString(),text,type,match:matchIndex+1,set:setIndex+1});}
function point(e,side,delta=1){
 if(![0,1].includes(side)||![1,-1].includes(delta))throw Error('Acción de marcador no válida.');
 const m=activeMatch(e),s=activeSet(e);if(m.winner!==null||s.winner!==null)throw Error('El set ya terminó. Usa Deshacer para corregirlo.');
 if(s.score[side]+delta<0)throw Error('El marcador no puede ser negativo.');
 s.score[side]+=delta;s.confirmed=s.confirmed.filter(t=>t<=s.score[0]+s.score[1]);s.winner=setWinner(s);
 if(s.winner!==null){log(e,'Set para '+e.clubs[s.winner].name+' ('+s.score.join('–')+').','set');const wins=matchWins(m);if(wins.some(n=>n===2)){m.winner=wins[0]===2?0:1;log(e,'Partido para '+e.clubs[m.winner].name+' ('+wins.join('–')+' en sets).','match');}}
 return e;
}
function confirmChange(e){const s=activeSet(e),at=pendingChange(s);if(at===null)throw Error('No hay cambio de lado pendiente.');s.confirmed.push(at);log(e,'Cambio de lado confirmado en el punto total '+at+'.','side');}
function nextSet(e){const m=activeMatch(e);if(m.winner!==null)throw Error('Este partido ha terminado; no se juega otro set.');if(activeSet(e).winner===null)throw Error('Termina el set actual.');if(m.currentSet>=2)throw Error('No hay más sets.');m.currentSet++;log(e,'Comienza el set '+(m.currentSet+1)+', a '+activeSet(e).target+' puntos.','set');}
function selectMatch(e,index){if(!Number.isInteger(index)||index<0||index>=e.matches.length)throw Error('Selecciona uno de los siete partidos.');e.currentMatch=index;}
function nextMatch(e){if(e.currentMatch>=6)throw Error('Ya estás en el último partido.');selectMatch(e,e.currentMatch+1);}
function validFinalScore(score,target){const high=Math.max(...score),low=Math.min(...score);return high===target&&low<=target-2||high>target&&high-low===2;}
function recordScores(e,matchIndex,scores){
 if(!Number.isInteger(matchIndex)||!e.matches[matchIndex]||!Array.isArray(scores)||scores.length!==3)throw Error('Resultados de partido no válidos.');
 const match=e.matches[matchIndex],updated=copy(match),wins=[0,0];let open=false,closed=false;
 for(let i=0;i<3;i++){
  const score=scores[i],set=updated.sets[i];
  if(score!==null&&(!Array.isArray(score)||score.length!==2||!score.every(n=>Number.isSafeInteger(n)&&n>=0&&n<=10000)))throw Error('Set '+(i+1)+': introduce dos puntos enteros, sin valores negativos.');
  if(score!==null&&closed)throw Error('El partido acaba con 2 sets ganados. Deja vacío el set '+(i+1)+' porque no se disputa.');
  if(score!==null&&open)throw Error('Termina el set anterior antes de anotar el set '+(i+1)+'.');
  set.score=score===null?[0,0]:copy(score);set.winner=setWinner(set);
  if(set.winner!==null&&!validFinalScore(set.score,set.target))throw Error('Set '+(i+1)+': el resultado debe terminar a '+set.target+' o, si hay prórroga, con dos puntos de diferencia.');
  set.confirmed=set.confirmed.filter(t=>t<=set.score[0]+set.score[1]);
  if(set.winner!==null){wins[set.winner]++;updated.currentSet=i;if(wins[set.winner]===2)closed=true;}
  else if(!open&&!closed){updated.currentSet=i;open=true;}
 }
 updated.winner=wins[0]===2?0:wins[1]===2?1:null;
 const label=m=>m.sets.map((s,i)=>'S'+(i+1)+' '+(s.score.some(n=>n>0)||s.winner!==null?s.score.join('–'):'pendiente')).join(' / ');
 const before=label(match),after=label(updated);
 e.matches[matchIndex]=updated;
 log(e,'Marcadores anotados por sets. Antes: '+before+'. Ahora: '+after+'.'+(updated.winner!==null?' Partido para '+e.clubs[updated.winner].name+' ('+wins.join('–')+').':''),'results',matchIndex,updated.currentSet);
 return updated;
}
function substitute(e,side,slot,incoming,pairIndex){
 const m=activeMatch(e),s=activeSet(e);if(![0,1].includes(side)||s.winner!==null||m.winner!==null)throw Error('Haz el cambio en un set abierto.');
 const club=e.clubs[side],before=copy(s.lineups[side]);let after;
 if(pairIndex!==undefined){if(!Number.isInteger(pairIndex)||!club.pairs[pairIndex])throw Error('Selecciona una pareja registrada.');after=copy(club.pairs[pairIndex]);}
 else {if(![0,1].includes(slot)||!club.pairs.flat().includes(incoming))throw Error('Selecciona una persona de la plantilla.');after=copy(before);after[slot]=incoming;}
 if(after[0]===after[1])throw Error('Una persona no puede ocupar ambas plazas.');
 if(after.every((n,i)=>n===before[i]))throw Error('La alineación no cambia.');
 // The team match reserves a distinct registered pair for each possible set.
 if(m.team){for(let i=0;i<m.currentSet;i++)if(m.sets[i].lineups[side].some(n=>after.includes(n)))throw Error('En el partido por equipos cada persona solo puede disputar un set.');for(let i=m.currentSet+1;i<3;i++)if(m.sets[i].lineups[side].some(n=>after.includes(n)))throw Error('Esa persona está prevista en otro set del partido por equipos. Selecciona la suplente o uno de sus jugadores.');}
 s.lineups[side]=after;
 if(!m.team)for(let i=m.currentSet+1;i<3;i++)m.sets[i].lineups[side]=copy(after);
 log(e,e.clubs[side].name+': sale '+before.join(' + ')+'; entra '+after.join(' + ')+'. Marcador '+s.score.join('–')+'.','substitution');return e.log[0];
}
function configurePair(e,matchIndex,side,pairIndex){
 if(!Number.isInteger(matchIndex)||!e.matches[matchIndex]||![0,1].includes(side)||!e.clubs[side].pairs[pairIndex])throw Error('Alineación no válida.');
 const m=e.matches[matchIndex];if(m.team)throw Error('El equipo usa las tres parejas titulares, una por set.');
 if(m.sets.some(s=>s.score.some(n=>n>0)||s.winner!==null))throw Error('No puedes reescribir la alineación de un partido empezado. Usa el registro de sustituciones.');
 m.sets.forEach(s=>s.lineups[side]=copy(e.clubs[side].pairs[pairIndex]));
}
function teamSetLocked(match,index){return match.winner!==null||match.sets[index].winner!==null||match.sets[index].score.some(n=>n>0);}
function moveTeamPair(e,side,from,to){
 const matchIndex=e.matches.findIndex(m=>m.team),match=e.matches[matchIndex];
 if(!match||![0,1].includes(side)||![from,to].every(i=>Number.isInteger(i)&&i>=0&&i<3)||from===to)throw Error('Selecciona dos posiciones distintas del partido por equipos.');
 const first=Math.min(from,to),last=Math.max(from,to);
 if(Array.from({length:last-first+1},(_,i)=>first+i).some(i=>teamSetLocked(match,i)))throw Error('Solo puedes cambiar el orden de los sets que aún no han empezado. Los ya disputados conservan su pareja.');
 const before=match.sets.map(s=>copy(s.lineups[side])),after=copy(before);
 const [moving]=after.splice(from,1);after.splice(to,0,moving);
 match.sets.forEach((s,i)=>s.lineups[side]=after[i]);
 const label=pairs=>pairs.map((p,i)=>'Set '+(i+1)+': '+p.join(' + ')).join(' / ');
 log(e,'Orden de parejas de '+e.clubs[side].name+' actualizado. Antes: '+label(before)+'. Ahora: '+label(after)+'.','lineup',matchIndex,to);
 return e.log[0];
}
function summary(e){const wins=[0,1].map(side=>e.matches.filter(m=>m.winner===side).length);return {wins,complete:e.matches.every(m=>m.winner!==null),winner:wins[0]>wins[1]?0:wins[1]>wins[0]?1:null};}
function statistics(e,side){
 if(![0,1].includes(side))throw Error('Equipo no válido.');
 const result={played:0,wins:0,losses:0,setsFor:0,setsAgainst:0,pointsFor:0,pointsAgainst:0};
 e.matches.forEach(m=>{if(m.winner!==null){result.played++;result[m.winner===side?'wins':'losses']++;}m.sets.forEach(s=>{if(s.winner!==null)result[s.winner===side?'setsFor':'setsAgainst']++;result.pointsFor+=s.score[side];result.pointsAgainst+=s.score[1-side];});});
 return result;
}
function validateDatabase(value){
 const bad=()=>{throw Error('La copia de la liga contiene datos no válidos.');};
 if(!value||value.version!==1||!Array.isArray(value.clubs)||!Array.isArray(value.encounters))bad();
 const validId=id=>typeof id==='string'&&id.length>0&&id.length<150;
 value.clubs.forEach(c=>{validateClub(c);if(!validId(c.id))bad();});
 if(new Set(value.clubs.map(c=>c.id)).size!==value.clubs.length)bad();
 value.encounters.forEach(e=>{
  if(!validId(e.id)||!['local','autonomica'].includes(e.kind)||!Array.isArray(e.clubs)||e.clubs.length!==2||!Number.isInteger(e.currentMatch)||e.currentMatch<0||e.currentMatch>6||!Array.isArray(e.matches)||e.matches.length!==7||!Array.isArray(e.log))bad();
  e.clubs.forEach(c=>{validateClub(c);if(!value.clubs.some(v=>v.id===c.id))bad();});if(e.clubs[0].id===e.clubs[1].id)bad();
  e.matches.forEach((m,i)=>{
   if(m.team!==(i===3)||!Number.isInteger(m.currentSet)||m.currentSet<0||m.currentSet>2||!Array.isArray(m.sets)||m.sets.length!==3||![null,0,1].includes(m.winner))bad();
   m.sets.forEach((s,j)=>{
    if(s.target!==[21,21,15][j]||!Array.isArray(s.score)||s.score.length!==2||!s.score.every(n=>Number.isSafeInteger(n)&&n>=0&&n<=10000)||!Array.isArray(s.confirmed)||!Array.isArray(s.lineups)||s.lineups.length!==2)bad();
    const interval=s.target===15?5:7,total=s.score[0]+s.score[1];
    if(s.confirmed.some((n,k)=>n!==interval*(k+1)||n>total)||s.winner!==setWinner(s)||s.winner!==null&&!validFinalScore(s.score,s.target))bad();
    s.lineups.forEach((p,side)=>{if(!Array.isArray(p)||p.length!==2||p[0]===p[1]||p.some(n=>!e.clubs[side].pairs.flat().includes(n)))bad();});
    if(j<m.currentSet&&s.winner===null||j>m.currentSet&&(total!==0||s.winner!==null))bad();
   });
   const wins=matchWins(m),winner=wins[0]===2?0:wins[1]===2?1:null;
   if(wins.some(n=>n>2)||m.winner!==winner)bad();
   if(m.sets[0].winner!==null&&m.sets[0].winner===m.sets[1].winner&&(m.currentSet!==1||m.sets[2].score.some(n=>n>0)||m.sets[2].winner!==null))bad();
   if(m.team)for(const side of [0,1]){const players=m.sets.flatMap(s=>s.lineups[side]);if(new Set(players).size!==players.length)bad();}
  });
  e.log.forEach(l=>{if(!l||typeof l.text!=='string'||typeof l.type!=='string'||!Number.isFinite(Date.parse(l.at))||!Number.isInteger(l.match)||l.match<1||l.match>7||!Number.isInteger(l.set)||l.set<1||l.set>3)bad();});
 });
 if(new Set(value.encounters.map(e=>e.id)).size!==value.encounters.length||value.active!==null&&!value.encounters.some(e=>e.id===value.active))bad();
 return copy(value);
}
return {copy,validateClub,validateDatabase,createEncounter,activeMatch,activeSet,setWinner,matchWins,pendingChange,point,confirmChange,nextSet,nextMatch,selectMatch,recordScores,substitute,configurePair,teamSetLocked,moveTeamPair,summary,statistics};
});
