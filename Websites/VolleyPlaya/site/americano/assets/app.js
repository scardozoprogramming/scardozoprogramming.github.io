(() => {
'use strict';
const host = document.getElementById('americano-app');
if (!host) return;
const STORE = 'americano-open-play-v6-multicategoria'; // Se conserva la clave para recuperar jornadas V8 anteriores.
const BACKUP_SCHEMA = 'americano-open-play-backup';
let storageOk = true;
let lastSavedAt = null;
const genderOptions = [['open','Todos contra todos'],['f','Femenino'],['m','Masculino'],['mixed','Mixto · pareja mujer + hombre']];
const categoryOptions = [['open','Abierto · todos los niveles'],['bronce','Bronce'],['plata','Plata'],['oro','Oro']];
const genderPlayerOptions = [['f','Mujer'],['m','Hombre']];
const stratOptions = [['mixed','Mixto · variedad y equilibrio'],['classic','Americano clásico · variedad'],['balance','Equilibrar nivel']];
const genderLabels = Object.fromEntries(genderOptions);
const categoryLabels = Object.fromEntries(categoryOptions);
const stratLabels = Object.fromEntries(stratOptions);
const samples = ['Ana','Bruno','Carla','Diego','Elena','Fabio','Gabriela','Hugo','Inés','Javier','Karen','Luis','Marta','Nicolás','Olga','Pablo','Raquel','Sergio','Teresa','Víctor'];
const baseEntry = i => ({name:'',gender:i%2===0?'f':'m',category:['plata','oro','bronce'][i%3],level:3,from:'',until:''});
const defaultDivision = id => ({id,name:'Abierto general',gender:'open',category:'open',strategy:'mixed'});
const localInputDate = date => {const d=new Date(date.getTime()-date.getTimezoneOffset()*60000);return d.toISOString().slice(0,16);};
const defaultSchedule=()=>{const now=new Date();now.setSeconds(0,0);const end=new Date(now.getTime()+3*3600000);return {startLocal:localInputDate(now),endLocal:localInputDate(end)};};
const fresh = () => ({phase:'setup',step:1,setup:{courtCount:2,count:12,entries:Array.from({length:12},(_,i)=>baseEntry(i)),divisions:[defaultDivision(1)],courtDivisions:[1,1],...defaultSchedule()},duration:15,auto:true,players:[],divisions:[],courts:[],history:[],pairs:{},events:[],nextPlayer:1,nextDivision:2,nextCourt:1,nextMatch:1,tab:'courts',editing:null,editingDivision:null,inspect:[1,2],compatFilter:'all',rankingFilter:'all',rankSort:'avg',sessionStartedAt:null,sessionActivatedAt:null,sessionPlannedStart:null,sessionPlannedEnd:null,sessionEndedAt:null,manualEndRequested:false,endReason:null,sessionId:null,notice:''});
const tabHashes={courts:'pistas',players:'jugadores',divisions:'competiciones',compat:'compatibilidad',ranking:'clasificacion',history:'historial',summary:'resumen',excel:'datos'};
const requestedTab=()=>Object.keys(tabHashes).find(key=>tabHashes[key]===location.hash.slice(1));
let s=fresh();
try {const saved=JSON.parse(localStorage.getItem(STORE)||'null');if(saved){const candidate=Object.assign(fresh(),saved);validateBackup({schema:BACKUP_SCHEMA,data:candidate});s=Object.assign(candidate,{notice:''});}}catch(err){}
if(s.phase==='live' && requestedTab())s.tab=requestedTab();
delete s.clock;
const html = x => String(x??'').replace(/[&<>"']/g,c=>({'&':'&amp;','<':'&lt;','>':'&gt;','"':'&quot;',"'":'&#39;'}[c]));
const fmt = m => String(Math.floor(m/60)).padStart(2,'0')+':'+String(m%60).padStart(2,'0');
const nowISO=()=>new Date().toISOString();
const fmtClock=iso=>{if(!iso)return 'Sin registrar';const d=new Date(iso);return Number.isNaN(d.getTime())?'Sin registrar':d.toLocaleTimeString('es-ES',{hour:'2-digit',minute:'2-digit',second:'2-digit'});};
const fmtDateTime=iso=>{if(!iso)return 'Sin registrar';const d=new Date(iso);return Number.isNaN(d.getTime())?'Sin registrar':d.toLocaleString(window.VolleyI18n?.language==='en'?'en-GB':'es-ES',{day:'2-digit',month:'2-digit',year:'numeric',hour:'2-digit',minute:'2-digit',second:'2-digit'});};
const elapsed=(a,b)=>a&&b&&Number.isFinite(Date.parse(a))&&Number.isFinite(Date.parse(b))?Math.max(0,Math.round((Date.parse(b)-Date.parse(a))/60000)):null;
const realClock=()=>{const d=new Date();return d.getHours()*60+d.getMinutes()};
const gameCount=()=>s.courts.filter(c=>c.match).length;
const afterStart=()=>!s.sessionPlannedStart||Date.now()>=Date.parse(s.sessionPlannedStart);
const afterEnd=()=>!!s.sessionPlannedEnd&&Date.now()>=Date.parse(s.sessionPlannedEnd);
const canAssign=()=>s.phase==='live'&&!s.manualEndRequested&&!s.sessionEndedAt&&afterStart()&&!afterEnd();
const sessionState=()=>s.sessionEndedAt?'Finalizada':(s.manualEndRequested||afterEnd())?'Cierre en curso':afterStart()?'En juego':'Programada';
function writeLifecycle(message){s.events.unshift({time:fmtClock(nowISO()),timestamp:nowISO(),message});s.events=s.events.slice(0,40)}
function syncLifecycle(){
 if(s.phase!=='live'||s.sessionEndedAt)return;
 if(afterEnd()&&!s.manualEndRequested){s.manualEndRequested=true;s.endReason='Fin del horario previsto';writeLifecycle('Hora límite alcanzada: no se asignarán más partidos; los que están en curso podrán terminar.');}
 if(afterStart()&&!s.sessionActivatedAt){s.sessionActivatedAt=nowISO();writeLifecycle('Comienza el horario efectivo de la jornada.');}
 if(s.manualEndRequested&&!gameCount()){s.sessionEndedAt=nowISO();s.tab='summary';writeLifecycle('Jornada cerrada: todos los partidos en curso han terminado.');}
}

function backupName(){
 const id=(s.sessionId || 'preparacion').replace(/[^a-zA-Z0-9-]/g,'_');
 return `Americano_Copia_${id}_${new Date().toISOString().slice(0,10)}.json`;
}
function exportBackup(){
 const copy={...s,editing:null,editingDivision:null,notice:''};
 const payload={schema:BACKUP_SCHEMA,version:9,createdAt:nowISO(),data:copy};
 const blob=new Blob([JSON.stringify(payload,null,2)],{type:'application/json;charset=utf-8'});
 const url=URL.createObjectURL(blob),link=document.createElement('a');
 link.href=url;link.download=backupName();document.body.append(link);link.click();link.remove();
 setTimeout(()=>URL.revokeObjectURL(url),4000);
}
function validateBackup(x){
 if(x?.schema!==BACKUP_SCHEMA||!x.data||!['setup','live'].includes(x.data.phase))throw new Error('Formato de copia no reconocido.');
 const d=x.data;
 if(!Array.isArray(d.players)||!Array.isArray(d.courts)||!Array.isArray(d.divisions)||!Array.isArray(d.history)||!Array.isArray(d.setup?.entries))throw new Error('La copia no contiene una jornada completa.');
 if(d.players.length>5000||d.history.length>100000||d.courts.length>200||d.divisions.length>100)throw new Error('El archivo supera los límites de seguridad.');
 if(d.players.some(p=>!p||!Number.isInteger(p.id)||typeof p.name!=='string'||p.name.length>200))throw new Error('Hay datos de jugadores no válidos.');
 if(d.courts.some(c=>!c||!Number.isInteger(c.id)||c.match&&(!Array.isArray(c.match.a)||!Array.isArray(c.match.b)||c.match.a.length!==2||c.match.b.length!==2)))throw new Error('Hay partidos sin estructura válida.');
 const ids=new Set(d.players.map(p=>p.id));
 if(ids.size!==d.players.length || new Set(d.courts.map(c=>c.id)).size!==d.courts.length)throw new Error('Hay identificadores duplicados.');
 const active=d.courts.flatMap(c=>c.match?[...c.match.a,...c.match.b]:[]);
 if(active.some(id=>!ids.has(id))||new Set(active).size!==active.length)throw new Error('Un participante está asignado de forma incorrecta.');
 if(d.divisions.some(v=>!v||!Number.isInteger(v.id)||typeof v.name!=='string')||!Array.isArray(d.events)||!d.pairs||typeof d.pairs!=='object')throw new Error('Configuración incompleta.');
 return d;
}
function savedIndicator(){
 return `<div class="save-indicator ${storageOk?'':'save-error'}" role="status" aria-live="polite"><span class="save-dot"></span>${storageOk?'Guardado automáticamente en este navegador':'No se puede guardar en este navegador: descarga una copia JSON'}</div>`;
}
const minute = t => t?Number(t.slice(0,2))*60+Number(t.slice(3,5)):null;
const pairKey = (a,b)=>[a,b].sort((x,y)=>x-y).join(':');
const P=id=>s.players.find(p=>p.id===id);
const D=id=>s.divisions.find(d=>d.id===id);
const personName=id=>html(P(id)?.name||'Jugador');
const option=(items,current)=>items.map(([id,label])=>`<option value="${html(id)}" ${String(id)===String(current)?'selected':''}>${html(label)}</option>`).join('');
const divisionOptions=current=>option(s.divisions.map(d=>[d.id,d.name]),current);
const occupied=()=>new Set(s.courts.flatMap(c=>c.match?[...c.match.a,...c.match.b]:[]));
const onTime=p=>(!p.from||minute(p.from)<=realClock())&&(!p.until||minute(p.until)>realClock());
const ready=p=>!p.left&&p.available&&onTime(p);
const belongs=(p,d)=>!!d&&(d.gender==='open'||d.gender==='mixed'||p.gender===d.gender)&&(d.category==='open'||p.category===d.category);
const eligible=d=>{const occ=occupied();return s.players.filter(p=>ready(p)&&belongs(p,d)&&!occ.has(p.id));};
const enoughPlayers=d=>{const e=eligible(d);return d?.gender==='mixed'?e.filter(p=>p.gender==='f').length>=2&&e.filter(p=>p.gender==='m').length>=2:e.length>=4;};
const partners=(a,b)=>s.pairs[pairKey(a,b)]||null;
const compIndex=t=>t?.n?Math.max(5,Math.min(95,Math.round(50+(t.n/(t.n+4))*((t.wins/t.n-t.expected/t.n)*95+((t.for-t.against)/t.n)*1.4)))):null;
const conf=n=>n>=6?'Alta':n>=3?'Media':'Baja';
const probability=(ra,rb)=>1/(1+Math.pow(10,(rb-ra)/400));
function teamRating(ids){let average=(P(ids[0]).rating+P(ids[1]).rating)/2,t=partners(ids[0],ids[1]),comp=compIndex(t);return average+(comp==null?0:(comp-50)*1.5*Math.min(1,t.n/6));}
const winChance=(a,b)=>probability(teamRating(a),teamRating(b));
function createPlayer(raw){const base={bronce:870,plata:1000,oro:1130}[raw.category]||1000;return {id:s.nextPlayer++,name:raw.name.trim(),gender:raw.gender,category:raw.category,level:raw.level||3,from:raw.from||'',until:raw.until||'',available:raw.available!==false,left:false,pendingExit:false,played:0,rests:0,wait:0,wins:0,points:0,against:0,rating:base+((raw.level||3)-3)*26,partners:{},rivals:{}};}
function writeEvent(message){s.events.unshift({time:fmtClock(nowISO()),timestamp:nowISO(),message});s.events=s.events.slice(0,40);}
function record(match,court,ended){
 const A=[...match.a],B=[...match.b],sa=Number(match.sa),sb=Number(match.sb);
 const ra=(P(A[0]).rating+P(A[1]).rating)/2,rb=(P(B[0]).rating+P(B[1]).rating)/2,expectedA=probability(ra,rb);
 for(const obj of [{team:A,others:B,pts:sa,opp:sb,exp:expectedA},{team:B,others:A,pts:sb,opp:sa,exp:1-expectedA}]){
  const k=pairKey(obj.team[0],obj.team[1]),t=s.pairs[k]||(s.pairs[k]={n:0,wins:0,for:0,against:0,expected:0});
  t.n++;t.wins+=obj.pts>obj.opp?1:0;t.for+=obj.pts;t.against+=obj.opp;t.expected+=obj.exp;
  for(const id of obj.team){const p=P(id);p.played++;p.wins+=obj.pts>obj.opp?1:0;p.points+=obj.pts;p.against+=obj.opp;
   const mate=obj.team.find(x=>x!==id);p.partners[mate]=(p.partners[mate]||0)+1;
   for(const other of obj.others)p.rivals[other]=(p.rivals[other]||0)+1;
   p.rating=Math.max(400,Math.min(1700,p.rating+24*((obj.pts>obj.opp?1:0)-obj.exp)));
   if(p.pendingExit){p.left=true;p.available=false;p.pendingExit=false;}
  }
 }
 s.history.unshift({id:match.id||s.nextMatch++,court,divisionId:match.divisionId,divisionName:match.divisionName,gender:match.gender,category:match.category,start:match.start??null,ended:typeof ended==='number'?ended:null,startedAt:match.startedAt||null,endedAt:typeof ended==='string'?ended:null,a:A,b:B,sa,sb,expectedA});
}
function possiblePairings(ids,d){const [a,b,c,x]=ids,variants=[[[a,b],[c,x]],[[a,c],[b,x]],[[a,x],[b,c]]];return variants.filter(([t1,t2])=>d.gender!=='mixed'||(P(t1[0]).gender!==P(t1[1]).gender&&P(t2[0]).gender!==P(t2[1]).gender));}
function pickMatch(d){
 const pool=eligible(d).sort((a,b)=>b.wait-a.wait||a.played-b.played||a.id-b.id);
 if(pool.length<4)return null;
 let sets=[];
 if(d.gender==='mixed'){
  const women=pool.filter(p=>p.gender==='f').slice(0,9),men=pool.filter(p=>p.gender==='m').slice(0,9);
  if(women.length<2||men.length<2)return null;
  for(let i=0;i<women.length;i++)for(let j=i+1;j<women.length;j++)for(let k=0;k<men.length;k++)for(let l=k+1;l<men.length;l++)sets.push([women[i].id,women[j].id,men[k].id,men[l].id]);
 }else{
  const ids=pool.slice(0,13).map(p=>p.id);
  for(let i=0;i<ids.length-3;i++)for(let j=i+1;j<ids.length-2;j++)for(let k=j+1;k<ids.length-1;k++)for(let l=k+1;l<ids.length;l++)sets.push([ids[i],ids[j],ids[k],ids[l]]);
 }
 const weight={classic:[900,85,210],mixed:[560,45,750],balance:[190,25,1520]}[d.strategy]||[560,45,750];
 let best=null,bestCost=Infinity;
 for(const ids of sets)for(const [a,b] of possiblePairings(ids,d)){
  const repeated=(partners(a[0],a[1])?.n||0)+(partners(b[0],b[1])?.n||0);
  let opposing=0;for(const x of a)for(const y of b)opposing+=P(x).rivals[y]||0;
  const imbalance=Math.abs(winChance(a,b)-.5);
  const waiting=ids.reduce((v,id)=>v+P(id).wait*55-P(id).played*3,0);
  const cost=repeated*weight[0]+opposing*weight[1]+imbalance*weight[2]-waiting;
  if(cost<bestCost){bestCost=cost;best={a,b};}
 }
 return best;
}
function assign(c){
 if(!canAssign()||!c||c.match||c.closing)return false;
 const d=D(c.divisionId);if(!d)return false;
 const picked=pickMatch(d);if(!picked)return false;
 const selected=new Set([...picked.a,...picked.b]);
 for(const p of eligible(d)){if(selected.has(p.id))p.wait=0;else{p.wait++;p.rests++;}}
 c.match={id:s.nextMatch++,divisionId:d.id,divisionName:d.name,gender:d.gender,category:d.category,startedAt:nowISO(),a:picked.a,b:picked.b,sa:'',sb:''};c.delayed=false;
 writeEvent(`Pista ${c.id} · ${d.name}: ${[...selected].map(id=>P(id).name).join(', ')}.`);
 return true;
}
function fill(){if(!canAssign())return 0;let count=0;const ordered=s.courts.slice().sort((a,b)=>{
 const da=D(a.divisionId),db=D(b.divisionId),spec=d=>(d?.gender==='open'?0:1)+(d?.category==='open'?0:1);
 return spec(db)-spec(da)||a.id-b.id;
});for(const c of ordered)if(assign(c))count++;return count;}
function finish(c){
 if(!c?.match)return;
 const m=c.match,sa=Number(m.sa),sb=Number(m.sb);
 if(m.sa===''||m.sb===''||!Number.isInteger(sa)||!Number.isInteger(sb)||sa<0||sb<0||sa===sb){s.notice='Registra ambos marcadores con números enteros, sin empate.';return;}
 record(m,c.id,nowISO());writeEvent(`Pista ${c.id} · ${m.divisionName} finalizada ${sa}–${sb}.`);
 c.match=null;c.delayed=false;
 if(c.closing){s.courts=s.courts.filter(x=>x!==c);writeEvent(`Pista ${c.id} retirada al terminar.`);}
 syncLifecycle();
 const assigned=s.auto?fill():0;
 s.notice=`Partido guardado. Compatibilidad y clasificación actualizadas.${assigned?' Se asignó un nuevo partido.':''}`;
}
function availableMessage(d){const all=eligible(d);if(d?.gender==='mixed')return `Mixto requiere 2 mujeres y 2 hombres libres. Ahora hay ${all.filter(p=>p.gender==='f').length} mujeres y ${all.filter(p=>p.gender==='m').length} hombres elegibles en ${d.name}.`;return `Se necesitan cuatro jugadores libres de ${d?.name||'esta competición'}. Disponibles: ${all.length}.`;}
function adjustCount(n){s.setup.count=Math.max(0,Math.min(160,n));s.setup.entries=Array.from({length:s.setup.count},(_,i)=>s.setup.entries[i]||baseEntry(i));}
function adjustCourts(n){s.setup.courtCount=Math.max(1,Math.min(16,n));s.setup.courtDivisions=Array.from({length:s.setup.courtCount},(_,i)=>s.setup.courtDivisions[i]||s.setup.divisions[0].id);}
function newDivision(){return {id:s.nextDivision++,name:'Nueva competición',gender:'open',category:'open',strategy:'mixed'};}
function start(demo=false){
 let raw=[];
 if(demo){
  const genders=['f','m','f','m','f','m','f','m','f','m','f','m','f','m','f','m','f','m','f','m'];
  const levels=['plata','oro','plata','oro','plata','oro','plata','oro','bronce','oro','oro','plata','oro','bronce','bronce','oro','plata','plata','oro','bronce'];
  raw=samples.map((name,i)=>({name,gender:genders[i],category:levels[i],level:i%5+1}));
 }else{
  raw=s.setup.entries.map(p=>({...p,name:p.name.trim()}));
  if(raw.some(p=>!p.name)){s.notice='Escribe todos los nombres o reduce el número inicial de jugadores.';return false;}
  if(new Set(raw.map(p=>p.name.toLowerCase())).size!==raw.length){s.notice='Hay nombres repetidos. Usa nombres distintos para identificarlos.';return false;}
 }
 const begin=new Date(s.setup.startLocal||''),close=new Date(s.setup.endLocal||'');
 if(!demo&&(Number.isNaN(begin.getTime())||Number.isNaN(close.getTime())||close<=begin)){s.notice='Comprueba el inicio y el fin de la jornada: la hora final debe ser posterior a la inicial.';return false;}
 s.players=[];s.courts=[];s.history=[];s.pairs={};s.events=[];s.nextPlayer=1;s.nextMatch=1;s.nextCourt=1;
 s.sessionPlannedStart=demo?new Date(Date.now()-300000).toISOString():begin.toISOString();
 s.sessionPlannedEnd=demo?new Date(Date.now()+10800000).toISOString():close.toISOString();
 s.sessionEndedAt=null;s.manualEndRequested=false;s.endReason=null;s.sessionActivatedAt=null;
 raw.forEach(p=>s.players.push(createPlayer(p)));
 if(demo){
  s.divisions=[{id:1,name:'Masculino Oro',gender:'m',category:'oro',strategy:'mixed'}, {id:2,name:'Femenino Plata',gender:'f',category:'plata',strategy:'mixed'},{id:3,name:'Abierto general',gender:'open',category:'open',strategy:'mixed'}];
  s.nextDivision=4;
  const records=[[[2,4],[6,8],21,18,1],[[1,3],[5,7],17,21,2],[[9,12],[11,14],21,17,3],[[2,6],[8,10],21,16,1],[[1,5],[3,17],21,19,2],[[13,16],[15,20],21,18,3],[[2,8],[4,10],19,21,1],[[3,7],[1,17],18,21,2],[[9,14],[11,12],17,21,3],[[4,6],[2,16],21,19,1],[[5,17],[1,7],21,18,2],[[13,20],[15,18],21,18,3]];
  records.forEach((r,i)=>{const div=s.divisions.find(d=>d.id===r[4]);record({id:s.nextMatch++,a:r[0],b:r[1],sa:r[2],sb:r[3],start:480+i*15,divisionId:div.id,divisionName:div.name,gender:div.gender,category:div.category},i%3+1,495+i*15)});
  s.courts=[{id:1,divisionId:1,match:null,closing:false,delayed:false},{id:2,divisionId:2,match:null,closing:false,delayed:false},{id:3,divisionId:3,match:null,closing:false,delayed:false}];s.nextCourt=4;s.inspect=[1,3];s.compatFilter='all';s.tab='divisions';
 }else{
  s.divisions=s.setup.divisions.map(d=>({...d}));
  s.courts=Array.from({length:s.setup.courtCount},(_,i)=>({id:s.nextCourt++,divisionId:s.setup.courtDivisions[i]||s.divisions[0].id,match:null,closing:false,delayed:false}));
  s.tab='courts';s.inspect=[s.players[0]?.id||0,s.players[1]?.id||0];
 }
 if(requestedTab())s.tab=requestedTab();
 s.phase='live';s.sessionStartedAt=nowISO();s.sessionId='AO-'+s.sessionStartedAt.replace(/[^0-9]/g,'').slice(0,14);syncLifecycle();fill();writeEvent(`Jornada iniciada con ${s.divisions.length} competición(es) y ${s.courts.length} pistas.`);
 s.notice=demo?'Demostración cargada: tres competiciones simultáneas y resultados ficticios.':'Jornada iniciada. Puedes modificar pistas, competiciones y participantes sin reiniciar.';
 return true;
}
function liveHeading(title,desc,actions=''){
 const schedule=`${fmtDateTime(s.sessionPlannedStart)} – ${fmtDateTime(s.sessionPlannedEnd)}`;
 return `<div class="panel-head"><div><div class="eyebrow">AMERICANO OPEN PLAY <span class="live-status-tag">● ${html(sessionState())}</span></div><h1>${title}</h1><p class="small muted">${desc}</p><div class="session-time-chips"><span>◷ Inicio previsto: <b>${html(fmtClock(s.sessionPlannedStart))}</b></span><span>⌁ Fin previsto: <b>${html(fmtClock(s.sessionPlannedEnd))}</b></span><span>◉ Ahora: <b>${html(fmtClock(nowISO()))}</b></span></div></div><div class="toolbar heading-actions">${actions}</div></div>`;
}
function setupView(){
 const steps=['Pistas','Jugadores','Registro','Competiciones','Horario'];let content='';
 if(s.step===1)content=`<div class="eyebrow">Paso 1 · instalación</div><h1>¿Cuántas pistas hay disponibles?</h1><p class="muted">Comienza por el número de pistas que puedes utilizar ahora mismo.</p><div class="big-counter"><button data-act="less-courts">−</button><strong>${s.setup.courtCount}</strong><button data-act="more-courts">+</button><span class="muted">pistas</span></div><div class="notice">Podrás añadir o retirar pistas a lo largo del día. Cada una funciona de forma independiente.</div>`;
 if(s.step===2)content=`<div class="eyebrow">Paso 2 · participantes</div><h1>¿Cuántos jugadores empiezan?</h1><p class="muted">Solo cuenta a las personas que están listas para inscribirse ahora. Otras podrán llegar después.</p><div class="big-counter"><button data-act="less-count">−</button><strong>${s.setup.count}</strong><button data-act="more-count">+</button><span class="muted">jugadores</span></div><div class="notice">Puedes comenzar con cero participantes. Los partidos necesitan al menos cuatro personas elegibles.</div>`;
 if(s.step===3)content=`<div class="eyebrow">Paso 3 · registro</div><h1>Registra los jugadores</h1><p class="muted">Indica nombre, modalidad de inscripción, categoría y nivel inicial. Los horarios son opcionales y también se pueden ajustar después.</p><div class="action-row" style="margin:10px 0"><button class="btn sm" data-act="prefill">✦ Nombres de ejemplo</button><button class="btn sm" data-act="clear-names">Vaciar nombres</button></div><div class="registration-scroll">${s.setup.entries.map((p,i)=>`<div class="entry-line"><span class="index">${i+1}</span><input data-entry="${i}" data-field="name" placeholder="Jugador ${i+1}" value="${html(p.name)}" aria-label="Nombre jugador ${i+1}"><select data-entry="${i}" data-field="gender" aria-label="Género jugador ${i+1}">${option(genderPlayerOptions,p.gender)}</select><select data-entry="${i}" data-field="category" aria-label="Categoría jugador ${i+1}">${option(categoryOptions.filter(([v])=>v!=='open'),p.category)}</select><select data-entry="${i}" data-field="level" aria-label="Nivel jugador ${i+1}">${option([1,2,3,4,5].map(n=>[n,'Nivel '+n]),p.level)}</select></div>`).join('')||'<div class="notice">No hay jugadores iniciales. Puedes añadirlos cuando empiece la jornada.</div>'}</div><p class="small muted">Nivel 1 = principiante · 3 = intermedio · 5 = avanzado. El nivel se recalcula gradualmente con los resultados.</p>`;
 if(s.step===4)content=`<div class="eyebrow">Paso 4 · varias competiciones</div><h1>Organiza categorías simultáneas</h1><p class="muted">Crea una o varias competiciones. Cada una tiene su modalidad y nivel. Después asigna una competición a cada pista.</p><div class="division-setup">${s.setup.divisions.map(d=>`<div class="division-form"><div class="field"><label>Nombre de la competición</label><input data-setup-division="${d.id}" data-field="name" value="${html(d.name)}" maxlength="45"></div><div class="field"><label>Modalidad</label><select data-setup-division="${d.id}" data-field="gender">${option(genderOptions,d.gender)}</select></div><div class="field"><label>Categoría</label><select data-setup-division="${d.id}" data-field="category">${option(categoryOptions,d.category)}</select></div><button class="btn danger sm" data-act="remove-setup-division" data-id="${d.id}" ${s.setup.divisions.length===1?'disabled':''}>Quitar</button></div>`).join('')}</div><div class="action-row" style="margin:12px 0"><button class="btn sm primary" data-act="add-setup-division">＋ Crear otra competición</button></div><div class="card" style="margin-top:12px"><h3>Asignación inicial de pistas</h3><div class="setup-courts">${s.setup.courtDivisions.map((divId,i)=>`<div class="field"><label>Pista ${i+1}</label><select data-setup-court="${i}">${option(s.setup.divisions.map(d=>[d.id,d.name]),divId)}</select></div>`).join('')}</div><p class="small muted">Puedes dejar dos pistas en una categoría y otra pista en otra. Más tarde podrás reasignarlas cuando estén libres.</p></div>`;
 if(s.step===5)content=`<div class="eyebrow">Paso 5 · horario de la jornada</div><h1>¿A qué hora comienza y termina?</h1><p class="muted">Indica la fecha y la hora previstas de inicio y fin. Ejemplo: de 13:00 a 16:00. La web utilizará la hora real del dispositivo.</p><div class="option-grid"><div class="field"><label>Inicio de jornada</label><input id="setup-start" type="datetime-local" value="${html(s.setup.startLocal||'')}"></div><div class="field"><label>Fin previsto de jornada</label><input id="setup-end" type="datetime-local" value="${html(s.setup.endLocal||'')}"></div></div><div class="notice"><strong>Regla de cierre:</strong> al alcanzar la hora final no se iniciarán partidos nuevos. Los partidos en curso serán los últimos y podrán finalizar normalmente. También podrás ordenar el cierre manualmente.</div>`;
 return `<div class="wizard"><div class="steps">${steps.map((label,i)=>`<div class="step ${s.step===i+1?'current':s.step>i+1?'complete':''}"><span>${s.step>i+1?'✓':i+1}</span><strong>${label}</strong></div>`).join('')}</div><div class="wizard-layout"><div class="card setup-main">${content}<div class="wizard-buttons"><button class="btn" data-act="back" ${s.step===1?'disabled':''}>← Atrás</button><button class="btn primary" data-act="${s.step===5?'start':'next'}">${s.step===5?'▶ Comenzar jornada':'Continuar →'}</button></div></div><details class="guide-aside"><summary>Ayuda y demostración</summary><div class="eyebrow">También para principiantes</div><h3>Una jornada, muchas modalidades</h3><p>✓ Masculino, Femenino, Mixto o Todos contra todos.</p><p>✓ Bronce, Plata, Oro o Abierto.</p><p>✓ Varias competiciones activas a la vez.</p><p>✓ Nadie ocupa dos pistas simultáneamente.</p><p>✓ La compatibilidad aprende con los resultados.</p><a class="btn" href="index.html#guia-uso" style="margin-top:10px">Ver la guía paso a paso</a><hr style="border:0;border-top:1px solid #dae5d2;margin:18px 0"><p class="small">¿Quieres probarlo sin configurar nada?</p><button class="btn dark" data-act="demo">✦ Cargar demo de 3 competiciones</button></details></div></div>`;
}
function sessionBanner(){
 const status=sessionState(),ongoing=gameCount();
 const message=s.sessionEndedAt?`Jornada cerrada el ${fmtDateTime(s.sessionEndedAt)}. No se pueden añadir partidos. Descarga el resumen en Excel.`:
 (s.manualEndRequested||afterEnd())?`Se ha alcanzado el fin de la jornada. No se asignarán más partidos. ${ongoing} partido(s) aún activo(s) pueden finalizar antes del resumen definitivo.`:
 !afterStart()?`Jornada programada: empieza el ${fmtDateTime(s.sessionPlannedStart)}. No se asignarán partidos hasta entonces.`:
 `Hora límite ${fmtDateTime(s.sessionPlannedEnd)}. Al llegar a esa hora se cerrarán las nuevas asignaciones, sin detener los partidos activos.`;
 return `<div class="${s.manualEndRequested||afterEnd()?'alert':'notice'}" style="margin-bottom:15px"><strong>● ${html(status)}.</strong> ${html(message)} ${s.sessionEndedAt?'<button class="btn sm primary" data-act="tab" data-tab="summary">Ver resumen final</button>':''}</div>`;
}
function statusPlayer(p){const court=s.courts.find(c=>c.match&&[...c.match.a,...c.match.b].includes(p.id));if(court)return ['En pista '+court.id+(p.pendingExit?' · saldrá':''),'blue'];if(p.left)return ['Retirado','gray'];if(!p.available)return ['En pausa','amber'];if(!onTime(p))return ['Fuera de horario','amber'];return ['Disponible',''];}
function courtCard(c){
 const d=D(c.divisionId),m=c.match,title=d?.name||'Sin competición';
 const label=c.closing?'Retiro pendiente':c.delayed?'Retrasada':m?'Jugando':'Libre';
 const status=c.closing?'red':c.delayed?'amber':m?'blue':'';
 let body='';
 if(m){const chance=Math.round(winChance(m.a,m.b)*100),ca=compIndex(partners(m.a[0],m.a[1])),cb=compIndex(partners(m.b[0],m.b[1]));
 body=`<div class="tiny muted" style="display:flex;justify-content:space-between;gap:6px"><span>Asignado ${html(fmtDateTime(m.startedAt))}</span><span>${m.startedAt?Math.max(0,Math.floor((Date.now()-Date.parse(m.startedAt))/60000))+' min transcurridos':'Sin duración previa'}</span></div><div class="match-teams"><div class="team"><small>Equipo A</small><strong>${m.a.map(personName).join(' + ')}</strong><span class="tiny muted">Pareja: ${ca===null?'Sin datos':ca+'/100'}</span></div><div class="versus">VS</div><div class="team green"><small>Equipo B</small><strong>${m.b.map(personName).join(' + ')}</strong><span class="tiny muted">Pareja: ${cb===null?'Sin datos':cb+'/100'}</span></div></div><div class="bar-label"><span>Pronóstico A ${chance}%</span><span>B ${100-chance}%</span></div><div class="bar"><span style="width:${chance}%"></span></div><div class="score-entry"><span>Marcador</span><input data-score="${c.id}" data-side="sa" type="number" min="0" aria-label="Puntos equipo A, pista ${c.id}" placeholder="A" value="${html(m.sa)}"><b>:</b><input data-score="${c.id}" data-side="sb" type="number" min="0" aria-label="Puntos equipo B, pista ${c.id}" placeholder="B" value="${html(m.sb)}"></div><div class="court-actions"><button class="btn sm ${c.delayed?'':'warning'}" data-act="delay" data-id="${c.id}">${c.delayed?'Quitar retraso':'◷ Retraso'}</button><button class="btn primary sm" data-act="finish" data-id="${c.id}">✓ Finalizar</button></div><div class="court-actions" style="margin-top:7px"><button class="btn sm ${c.closing?'':'danger'}" data-act="${c.closing?'keep-court':'remove-court'}" data-id="${c.id}">${c.closing?'Cancelar retiro':'Retirar pista al terminar'}</button></div>`;
 }else{
 body=`<div class="free-court"><div style="font-size:29px">🏐</div><h3>Pista disponible</h3><p class="small muted">${canAssign()?availableMessage(d):s.sessionEndedAt?'La jornada ha finalizado.':s.manualEndRequested||afterEnd()?'Ya no se asignan partidos nuevos.':'La jornada aún no ha comenzado.'}</p><div class="action-row" style="justify-content:center"><button class="btn primary sm" data-act="assign" data-id="${c.id}" ${!canAssign()||!enoughPlayers(d)?'disabled':''}>＋ Asignar partido</button><button class="btn danger sm" data-act="remove-court" data-id="${c.id}">Retirar pista</button></div></div><div class="field" style="margin-top:12px"><label>Asignar esta pista a</label><select data-court-div="${c.id}">${divisionOptions(c.divisionId)}</select></div>`;
 }
 return `<article class="court-card"><div class="court-head"><div><strong>Pista ${c.id}</strong><div class="tiny muted">${html(m?.divisionName||title)} · ${html(m?.gender?genderLabels[m.gender]:genderLabels[d?.gender])} · ${html(m?.category?categoryLabels[m.category]:categoryLabels[d?.category])}</div></div><span class="pill ${status}">${label}</span></div><div class="court-body">${body}</div></article>`;
}
function operationsHint(){
 const freeCourts=s.courts.filter(c=>!c.match&&!c.closing);
 const waiting=s.players.filter(p=>ready(p)&&!occupied().has(p.id)).length;
 const ongoing=gameCount();
 let label='Siguiente acción',content='',cta='';
 if(s.sessionEndedAt){content='La jornada está cerrada. Revisa el resumen y descarga el Excel definitivo.';cta='<button class="btn primary sm" data-act="tab" data-tab="summary">Ver resumen final →</button>';}
 else if(s.manualEndRequested||afterEnd()){content=`Cierre en curso: ${ongoing} partido(s) pendiente(s). Ya no se generarán nuevos encuentros.`;cta='<button class="btn sm" data-act="tab" data-tab="summary">Ver resumen provisional</button>';}
 else if(!afterStart()){content='La jornada está programada. Se comenzará a asignar cuando llegue la hora prevista.';cta='<button class="btn sm" data-act="tab" data-tab="players">Revisar participantes</button>';}
 else if(freeCourts.length&&waiting>=4){content=`Hay ${freeCourts.length} pista(s) libre(s) y ${waiting} jugadores disponibles. Puedes generar otra asignación.`;cta='<button class="btn primary sm" data-act="fill">Asignar pistas libres →</button>';}
 else if(ongoing){content='Las pistas están jugando o faltan participantes elegibles. Registra cada resultado cuando termine un partido.';cta='<button class="btn sm" data-act="tab" data-tab="players">Gestionar disponibilidad</button>';}
 else{content='Para empezar hacen falta una pista libre y cuatro jugadores elegibles para su competición.';cta='<button class="btn primary sm" data-act="tab" data-tab="players">Revisar jugadores →</button>';}
 return `<section class="action-banner" aria-label="Siguiente paso"><div class="action-banner-icon">↗</div><div class="action-banner-text"><span>${label}</span><strong>${content}</strong></div><div class="action-banner-cta">${cta}</div></section>`;
}
function courtsView(){const n=s.players.filter(ready).length;
 const metrics=[['Pistas operativas',s.courts.filter(c=>!c.closing).length],['Jugando',occupied().size],['Jugadores activos',n],['Partidos terminados',s.history.length]];
 return liveHeading('Control de pistas','La jornada utiliza horas reales. Cada partido conserva inicio y fin, y los últimos terminan aunque se alcance la hora de cierre.',`<button class="btn primary" data-act="add-court" ${s.sessionEndedAt?'disabled':''}>＋ Añadir pista</button><button class="btn danger" data-act="end-session" ${s.manualEndRequested||s.sessionEndedAt?'disabled':''}>■ Finalizar jornada</button>`)+sessionBanner()+operationsHint()+`<div class="stats-grid">${metrics.map(([label,value])=>`<div class="metric"><small>${label}</small><strong>${value}</strong></div>`).join('')}</div><div class="card"><div class="section-inline"><div><h3>Rotaciones automáticas</h3><p class="small muted">Las competiciones con filtros más específicos se asignan primero para reservar a sus participantes elegibles.</p></div><label class="toggle"><input type="checkbox" id="live-auto" ${s.auto?'checked':''}> Asignar al liberar</label></div><div class="action-row" style="margin-top:11px"><button class="btn dark sm" data-act="fill" ${!canAssign()?'disabled':''}>↻ Asignar pistas libres</button><label class="small muted">Duración prevista: <select id="live-duration">${option([10,15,20,25,30,45].map(x=>[x,x+' minutos']),s.duration)}</select></label></div></div><div class="section-heading"><h2>Pistas en juego</h2><span class="small muted">${s.divisions.length} competiciones configuradas</span></div><div class="court-grid">${s.courts.map(courtCard).join('')||'<div class="card">No hay pistas. Añade una para empezar.</div>'}</div><div class="bottom-grid"><div class="card"><h3>Jugadores disponibles</h3><div class="chips">${s.players.filter(p=>ready(p)&&!occupied().has(p.id)).sort((a,b)=>b.wait-a.wait).map(p=>`<span class="chip"><span translate="no">${html(p.name)}</span><small>${html(categoryLabels[p.category])} · ${p.rests} esperas</small></span>`).join('')||'<span class="small muted">Todos están ocupados o no disponibles.</span>'}</div><div class="notice" style="margin-top:12px">Un jugador puede pertenecer a varias competiciones elegibles, pero nunca aparecerá en dos partidos activos al mismo tiempo.</div></div><div class="card"><h3>Actividad</h3>${s.events.slice(0,5).map(x=>`<div class="log-line"><strong>${html(x.time)}</strong> · ${html(x.message)}</div>`).join('')||'<p class="small muted">Sin movimientos todavía.</p>'}</div></div>`;
}
function divisionsView(){return liveHeading('Competiciones simultáneas','Puedes llevar Femenino y Masculino al mismo tiempo o combinar categorías y un Abierto general.',`<button class="btn primary" data-act="add-division">＋ Nueva competición</button>`)+`<div class="division-cards">${s.divisions.map(d=>{const courts=s.courts.filter(c=>c.divisionId===d.id);return `<div class="card div-card"><div class="section-inline"><div><h3 translate="no">${html(d.name)}</h3><div class="small muted" style="margin-top:4px">${html(genderLabels[d.gender])} · ${html(categoryLabels[d.category])}</div></div><span class="pill">${courts.length} pistas</span></div><div class="grid-details"><div><strong>${eligible(d).length}</strong><small>Libres elegibles</small></div><div><strong>${s.history.filter(m=>m.divisionId===d.id).length}</strong><small>Partidos acabados</small></div><div><strong>${courts.filter(c=>c.match).length}</strong><small>En curso</small></div></div><div class="action-row"><button class="btn sm" data-act="edit-division" data-id="${d.id}">Editar reglas</button><button class="btn sm danger" data-act="delete-division" data-id="${d.id}" ${s.divisions.length===1||courts.length?'disabled':''}>Eliminar</button></div></div>`}).join('')}</div><div class="notice" style="margin-top:16px"><strong>Ejemplo:</strong> pista 1 = Masculino Oro, pista 2 = Femenino Plata y pista 3 = Abierto general. Puedes tener varias pistas por competición y reasignar cualquiera cuando quede libre. Si editas las reglas de una competición, se aplican a partidos futuros.</div>`;}
function playersView(){return liveHeading('Participantes','Altas, pausas, salida prevista y nivel. Las estadísticas sobreviven a las salidas.',`<button class="btn primary" data-act="add-player">＋ Registrar jugador</button>`)+`<div class="table-wrap"><table class="data-table"><thead><tr><th>Nombre</th><th>Género</th><th>Categoría</th><th>Nivel estimado</th><th>Horario</th><th>Jugados</th><th>Descansos</th><th>Estado</th><th>Acciones</th></tr></thead><tbody>${s.players.map(p=>{const [label,status]=statusPlayer(p);return `<tr><td><strong translate="no">${html(p.name)}</strong></td><td>${p.gender==='f'?'Femenino':'Masculino'}</td><td>${html(categoryLabels[p.category])}</td><td>${Math.round(p.rating)}</td><td>${html(p.from||'—')}–${html(p.until||'—')}</td><td>${p.played}</td><td>${p.rests}</td><td><span class="pill ${status}">${html(label)}</span></td><td><div class="toolbar"><button class="btn sm" data-act="toggle-player" data-id="${p.id}">${p.available?'Pausar':'Activar'}</button><button class="btn sm" data-act="edit-player" data-id="${p.id}">Editar</button><button class="btn danger sm" data-act="exit-player" data-id="${p.id}" ${p.left?'disabled':''}>Salir</button></div></td></tr>`}).join('')}</tbody></table></div><div class="notice" style="margin-top:13px">Los descansos son oportunidades de asignación que el jugador pudo disputar pero no recibió. Una pista retrasada mantiene bloqueados a sus cuatro jugadores. Las franjas horarias son opcionales; la disponibilidad debe confirmarse.</div>`;}
function matchInScope(m,scope){if(scope.startsWith('division:'))return m.divisionId===Number(scope.split(':')[1]);return true;}
function pairStats(a,b,scope){let st={n:0,wins:0,for:0,against:0,expected:0};for(const m of s.history){if(!matchInScope(m,scope))continue;const isA=m.a.includes(a)&&m.a.includes(b),isB=m.b.includes(a)&&m.b.includes(b);if(!isA&&!isB)continue;const pts=isA?m.sa:m.sb,against=isA?m.sb:m.sa;st.n++;st.wins+=pts>against?1:0;st.for+=pts;st.against+=against;st.expected+=isA?m.expectedA:1-m.expectedA;}return st.n?st:null;}
function cohort(scope){if(scope==='gender:f')return s.players.filter(p=>p.gender==='f');if(scope==='gender:m')return s.players.filter(p=>p.gender==='m');if(scope.startsWith('category:'))return s.players.filter(p=>p.category===scope.split(':')[1]);if(scope.startsWith('division:'))return s.players.filter(p=>belongs(p,D(Number(scope.split(':')[1]))));return s.players;}
const compatiblePair=(a,b,scope)=>scope==='gender:mixed'?P(a)?.gender!==P(b)?.gender:true;
function compatibilityView(){
 const scopes=[['all','General · todos los jugadores'],['gender:f','Por género · Femenino'],['gender:m','Por género · Masculino'],['gender:mixed','Por género · Parejas mixtas'],['category:bronce','Por nivel · Bronce'],['category:plata','Por nivel · Plata'],['category:oro','Por nivel · Oro'],...s.divisions.map(d=>['division:'+d.id,'Competición · '+d.name])];
 const group=cohort(s.compatFilter);if(!group.some(p=>p.id===s.inspect[0]))s.inspect[0]=group[0]?.id||0;if(!group.some(p=>p.id===s.inspect[1]))s.inspect[1]=group.find(p=>p.id!==s.inspect[0])?.id||0;
 if(s.compatFilter==='gender:mixed'&&P(s.inspect[0])?.gender===P(s.inspect[1])?.gender){s.inspect[1]=group.find(p=>p.id!==s.inspect[0]&&p.gender!==P(s.inspect[0])?.gender)?.id||0;}
 const [a,b]=s.inspect,pa=P(a),t=(a&&b&&a!==b&&compatiblePair(a,b,s.compatFilter))?pairStats(a,b,s.compatFilter):null,score=compIndex(t);
 const groupChoices=group.map(p=>[p.id,p.name]);
 const detail=a===b||!a||!b?'<div class="compat-hero">Selecciona dos jugadores distintos.</div>':score===null?'<div class="compat-hero"><div class="score" style="font-size:25px">Sin datos</div><p class="small muted">No hay partidos de esta pareja para el filtro elegido.</p></div>':`<div class="compat-hero"><div class="eyebrow">Índice orientativo de compatibilidad</div><div class="score">${score}<span style="font-size:16px"> / 100</span></div><div class="small muted">Confianza ${conf(t.n).toLowerCase()} · ${t.n} partidos juntos</div></div><div class="mini-stats"><div class="mini-stat"><b>${t.n}</b><small>Partidos juntos</small></div><div class="mini-stat"><b>${Math.round(100*t.wins/t.n)}%</b><small>Victorias</small></div><div class="mini-stat"><b>${((t.for-t.against)/t.n).toFixed(1)}</b><small>Diferencia media</small></div></div>`;
 const mates=group.filter(p=>p.id!==a&&compatiblePair(a,p.id,s.compatFilter)).map(p=>({p,t:pairStats(a,p.id,s.compatFilter)})).filter(o=>o.t).sort((x,y)=>compIndex(y.t)-compIndex(x.t));
 const matrix=group.slice(0,18);
 return liveHeading('Compatibilidad entre parejas','Filtra por género, categoría de nivel, una competición específica o la jornada completa.')+`<div class="card" style="margin-bottom:12px"><div class="field"><label>Mostrar compatibilidades de</label><select id="compat-filter">${option(scopes,s.compatFilter)}</select></div><p class="small muted" style="margin-top:8px">Los filtros de género y nivel seleccionan jugadores. El filtro por competición, además, utiliza solo los partidos registrados en esa competición.</p></div><div class="compare-grid"><div class="card"><h3>Comparar dos participantes</h3><div class="option-grid"><div class="field"><label>Jugador A</label><select id="inspect-a">${option(groupChoices,a)}</select></div><div class="field"><label>Jugador B</label><select id="inspect-b">${option(groupChoices,b)}</select></div></div>${detail}<div class="notice" style="margin-top:12px">Este índice compara resultados conjuntos con los esperados por su nivel y rivales. No es una probabilidad de victoria ni una medida concluyente con pocas partidas.</div></div><div class="card"><h3>Compañeros de ${pa?html(pa.name):'jugador'}</h3>${mates.length?mates.slice(0,8).map(({p,t})=>`<div class="statline"><div><strong translate="no">${html(p.name)}</strong><div class="tiny muted">${t.n} partidos · ${Math.round(100*t.wins/t.n)}% victorias</div></div><div style="text-align:right"><strong>${compIndex(t)}/100</strong><div class="tiny muted">Conf. ${conf(t.n).toLowerCase()}</div></div></div>`).join(''):'<p class="small muted">Sin parejas con resultados para este filtro.</p>'}</div></div><div class="card" style="margin-top:13px"><h3>Matriz de compatibilidad</h3><p class="small muted">Toca una casilla para analizar la pareja. «—» significa que todavía no hay datos en este filtro.</p><div class="matrix-scroll"><table class="matrix"><thead><tr><th>Jugador</th>${matrix.map(p=>`<th title="${html(p.name)}">${html(p.name.slice(0,3))}</th>`).join('')}</tr></thead><tbody>${matrix.map(x=>`<tr><th style="text-align:left" translate="no">${html(x.name)}</th>${matrix.map(y=>{if(x.id===y.id||!compatiblePair(x.id,y.id,s.compatFilter))return '<td><button disabled>·</button></td>';const t=pairStats(x.id,y.id,s.compatFilter),v=compIndex(t);return `<td><button title="${html(x.name+' con '+y.name)}" class="${v===null?'':v>=70?'high':v<40?'low':'known'} ${pairKey(x.id,y.id)===pairKey(a,b)?'active':''}" data-act="inspect" data-a="${x.id}" data-b="${y.id}">${v===null?'—':v}</button></td>`}).join('')}</tr>`).join('')}</tbody></table></div></div>`;
}
function individualPodium(rows,stats){
 const key=p=>s.rankSort==='rating'?String(p.rating):s.rankSort==='total'?String(stats.get(p.id).points):String(stats.get(p.id).points/stats.get(p.id).games)+':'+stats.get(p.id).points;
 return '<section class="card individual-podium"><h2>'+ (s.sessionEndedAt?'Podio individual':'Podio individual · provisional')+'</h2><p class="small muted">Según el filtro y el orden de esta clasificación. Si hay empate, acuerda el desempate antes de entregar las medallas.</p><ol>'+['🥇','🥈','🥉'].map((medal,i)=>{const p=rows[i];const tied=p?rows.filter(q=>key(q)===key(p)):[];return '<li><span>'+medal+' '+(i+1)+'.º</span><strong>'+(p?tied.length>1?'Empate por resolver':html(p.name):'Sin suficientes resultados')+'</strong>'+(tied.length>1?'<small>'+tied.map(q=>html(q.name)).join(' · ')+'</small>':'')+'</li>';}).join('')+'</ol></section>';
}
function rankingView(){const divFilters=[['all','Jornada completa'],...s.divisions.map(d=>['division:'+d.id,d.name])];const scope=s.rankingFilter;
 const stats=new Map(s.players.map(p=>[p.id,{games:0,points:0,against:0,wins:0}]));
 for(const m of s.history){if(!matchInScope(m,scope))continue;for(const id of [...m.a,...m.b]){const x=stats.get(id),isA=m.a.includes(id),forPts=isA?m.sa:m.sb,opp=isA?m.sb:m.sa;x.games++;x.points+=forPts;x.against+=opp;x.wins+=forPts>opp?1:0;}}
 const rows=s.players.filter(p=>stats.get(p.id).games>0);const avg=p=>stats.get(p.id).points/stats.get(p.id).games;
 rows.sort((a,b)=>s.rankSort==='rating'?b.rating-a.rating:s.rankSort==='total'?stats.get(b.id).points-stats.get(a.id).points:avg(b)-avg(a)||stats.get(b.id).points-stats.get(a.id).points);
 return liveHeading('Clasificación individual','Puedes comparar el ranking global o únicamente una competición.')+`<div class="card" style="margin-bottom:12px"><div class="action-row"><label class="field"><span>Competición</span><select id="rank-filter">${option(divFilters,scope)}</select></label><label class="field"><span>Ordenar por</span><select id="rank-sort">${option([['avg','Puntos por partido'],['total','Puntos acumulados'],['rating','Nivel estimado']],s.rankSort)}</select></label></div></div>${individualPodium(rows,stats)}<div class="table-wrap"><table class="data-table"><thead><tr><th>#</th><th>Jugador</th><th>Partidos</th><th>Puntos</th><th>% victorias</th><th>Diferencia</th><th>Puntos/partido</th><th>Nivel estimado</th></tr></thead><tbody>${rows.map((p,i)=>{const x=stats.get(p.id);return `<tr><td><span class="rank">${i+1}</span></td><td><strong translate="no">${html(p.name)}</strong></td><td>${x.games}</td><td>${x.points}</td><td>${Math.round(100*x.wins/x.games)}%</td><td>${x.points-x.against>0?'+':''}${x.points-x.against}</td><td>${avg(p).toFixed(1)}</td><td>${Math.round(p.rating)}</td></tr>`}).join('')||'<tr><td colspan="8">No hay partidos finalizados en este filtro.</td></tr>'}</tbody></table></div><div class="notice" style="margin-top:12px">La media por partido permite comparar asistentes con diferentes duraciones de participación. El nivel estimado se calcula globalmente, no solo a partir del filtro de clasificación.</div>`;
}
function summaryView(){
 const count=s.history.length,active=gameCount(),actualDuration=elapsed(s.sessionActivatedAt||s.sessionStartedAt,s.sessionEndedAt||nowISO());
 const valid=s.history.map(m=>elapsed(m.startedAt,m.endedAt)).filter(x=>x!==null);
 const unique=new Set(s.history.flatMap(m=>[...m.a,...m.b]));
 const ranked=s.players.filter(p=>p.played>0).slice().sort((a,b)=>b.points-a.points);
 const compRows=s.divisions.map(d=>{const ms=s.history.filter(m=>m.divisionId===d.id),ids=new Set(ms.flatMap(m=>[...m.a,...m.b])),time=ms.map(m=>elapsed(m.startedAt,m.endedAt)).filter(v=>v!==null);return {d,games:ms.length,players:ids.size,time:time.length?Math.round(time.reduce((a,b)=>a+b,0)/time.length):null}});
 return liveHeading('Resumen de jornada','Balance del evento y resultados por competición, disponibles para exportar a Excel.',`<button class="btn primary" data-act="export-xlsx">↓ Exportar resumen a Excel</button><button class="btn" data-act="tab" data-tab="ranking">Ver podio individual</button>`)+sessionBanner()+
 `<div class="stats-grid">${[['Partidos finalizados',count],['Jugadores que participaron',unique.size],['Competiciones',s.divisions.length],['Duración de jornada',actualDuration===null?'—':actualDuration+' min']].map(([label,value])=>`<div class="metric"><small>${label}</small><strong>${value}</strong></div>`).join('')}</div>`+
 `<div class="grid-2"><div class="card"><h3>Horario y cierre</h3><div class="summary-row"><span>Inicio previsto</span><b>${html(fmtDateTime(s.sessionPlannedStart))}</b></div><div class="summary-row"><span>Fin previsto</span><b>${html(fmtDateTime(s.sessionPlannedEnd))}</b></div><div class="summary-row"><span>Inicio efectivo</span><b>${html(fmtDateTime(s.sessionActivatedAt))}</b></div><div class="summary-row"><span>Fin efectivo</span><b>${s.sessionEndedAt?html(fmtDateTime(s.sessionEndedAt)):'Pendiente'}</b></div><div class="summary-row"><span>Causa del cierre</span><b>${html(s.endReason||'—')}</b></div><div class="summary-row"><span>Duración media por partido</span><b>${valid.length?Math.round(valid.reduce((a,b)=>a+b,0)/valid.length)+' min':'Sin datos reales'}</b></div></div><div class="card"><h3>Balance de jugadores</h3><div class="summary-row"><span>Inscritos</span><b>${s.players.length}</b></div><div class="summary-row"><span>Partidos aún activos</span><b>${active}</b></div><div class="summary-row"><span>Participaciones totales</span><b>${count*4}</b></div><div class="summary-row"><span>Puntos anotados (equipos)</span><b>${s.history.reduce((v,m)=>v+m.sa+m.sb,0)}</b></div><div class="summary-row"><span>Jugadores que descansaron</span><b>${s.players.filter(p=>p.rests>0).length}</b></div><div class="summary-row"><span>Jugador con más puntos</span><b>${ranked[0]?html(ranked[0].name)+' · '+ranked[0].points:'—'}</b></div></div></div>`+
 `<div class="card" style="margin-top:14px"><h3>Resultados por competición</h3><div class="table-wrap" style="margin-top:12px"><table class="data-table"><thead><tr><th>Competición</th><th>Modalidad</th><th>Categoría</th><th>Partidos</th><th>Jugadores</th><th>Duración media</th></tr></thead><tbody>${compRows.map(x=>`<tr><td><strong translate="no">${html(x.d.name)}</strong></td><td>${html(genderLabels[x.d.gender])}</td><td>${html(categoryLabels[x.d.category])}</td><td>${x.games}</td><td>${x.players}</td><td>${x.time===null?'—':x.time+' min'}</td></tr>`).join('')}</tbody></table></div></div>`+
 `<div class="notice" style="margin-top:14px">${s.sessionEndedAt?'Jornada finalizada: el Excel contiene el cierre definitivo, con fecha y hora de cada partido registrado.':'Resumen provisional: se actualizará hasta que terminen los partidos activos y la jornada quede cerrada.'}</div>`;
}
function excelView(){
 const complete=s.history.length,ongoing=s.courts.filter(c=>c.match).length;
 const exportName=window.AmericanoExcel?.fileName(s)||'Americano_Jornada.xlsx';
 const sheets=['Resumen','Jugadores','Competiciones','Pistas','Partidos','En curso','Clasificacion','Ranking categorias','Compatibilidad','Rivales','Actividad','Guia Excel'];
 return liveHeading('Excel y datos','Descarga una copia completa de esta jornada en un único archivo Excel (.xlsx).',
 `<button class="btn primary" data-act="export-xlsx">↓ Exportar jornada a Excel</button>`)+
 `<div class="stats-grid">${[['Jugadores',s.players.length],['Competiciones',s.divisions.length],['Partidos terminados',complete],['Partidos en curso',ongoing]].map(([label,value])=>`<div class="metric"><small>${label}</small><strong>${value}</strong></div>`).join('')}</div>
 <div class="grid-2"><div class="card"><div class="eyebrow">Descarga de jornada</div><h3>Todo en un mismo libro</h3><p class="small muted">El archivo contiene el estado de las pistas, los jugadores y todas las competiciones, además de clasificaciones, partidos y estadísticas de parejas.</p>
 <div class="export-file"><span class="export-file-icon">X</span><div style="min-width:0"><strong>${html(exportName)}</strong><div class="tiny muted">Formato .xlsx · compatible con Microsoft Excel</div></div></div>
 <div class="action-row" style="margin-top:15px"><button class="btn primary" data-act="export-xlsx">↓ Descargar archivo Excel</button></div>
 <div class="notice" style="margin-top:15px"><strong>Funciona sin servidor.</strong> El navegador genera el Excel directamente. No necesitas cuenta de Microsoft, conexión con OneDrive ni bibliotecas externas.</div>
 </div><div class="card"><h3>Hojas incluidas</h3><div class="export-sheets">${sheets.map((x,i)=>`<div class="export-sheet"><span>${i+1}</span><strong>${html(x)}</strong></div>`).join('')}</div></div></div>
 <div class="alert" style="margin-top:14px"><strong>Un archivo por jornada.</strong> Cada descarga Excel es una copia del estado actual; no sobrescribe archivos anteriores ni actualiza el repositorio.</div>
 <div class="card" style="margin-top:14px"><div class="section-inline"><div><div class="eyebrow">Protección de datos</div><h3>Guardar o recuperar esta jornada</h3><p class="small muted">Los datos se guardan automáticamente en este navegador. Para continuar en otro dispositivo o recuperarlos después de limpiar el navegador, utiliza una copia JSON. El Excel es para analizar y compartir, no para recuperar el estado editable.</p></div><span class="pill">Copia de seguridad</span></div><div class="action-row" style="margin-top:13px"><button class="btn dark" data-act="backup-json">↓ Descargar copia de seguridad (.json)</button><button class="btn" data-act="restore-json">↑ Recuperar jornada (.json)</button><input id="restore-file" type="file" accept=".json,application/json" hidden aria-label="Selecciona copia de seguridad JSON"></div><div class="notice" style="margin-top:12px">Antes de iniciar una jornada nueva, descarga el Excel final y, si quieres poder editarla en el futuro, guarda también una copia JSON.</div></div>`;
}
function historyView(){return liveHeading('Historial completo','Cada resultado conserva la competición y las reglas con las que se asignó.')+`<div class="card">${s.history.length?s.history.map(m=>`<div class="history-row"><div><strong>Pista ${m.court}</strong><div class="tiny muted">${fmtDateTime(m.startedAt)} – ${fmtDateTime(m.endedAt)}</div></div><div class="names">${m.a.map(personName).join(' + ')} <span class="muted">vs.</span> ${m.b.map(personName).join(' + ')}<div class="tiny muted">${html(m.divisionName)} · ${html(genderLabels[m.gender])} · ${html(categoryLabels[m.category])}</div></div><strong>${m.sa}–${m.sb}</strong></div>`).join(''):'<p class="small muted">No hay resultados todavía.</p>'}</div>`;}
function playerModal(){if(s.editing===null)return '';const p=s.editing?P(s.editing):{name:'',gender:'f',category:'plata',level:3,available:true,from:'',until:''};
 return `<div class="modal-backdrop" role="dialog" aria-modal="true" aria-label="Ficha de participante"><div class="modal"><div class="eyebrow">Participantes</div><h2>${s.editing?'Editar jugador':'Nuevo jugador'}</h2><div class="field"><label>Nombre</label><input id="new-name" maxlength="50" value="${html(p.name)}" placeholder="Nombre completo"></div><div class="option-grid"><div class="field"><label>Género</label><select id="new-gender">${option(genderPlayerOptions,p.gender)}</select></div><div class="field"><label>Categoría</label><select id="new-category">${option(categoryOptions.filter(([c])=>c!=='open'),p.category)}</select></div><div class="field"><label>Nivel inicial</label><select id="new-level">${option([1,2,3,4,5].map(x=>[x,'Nivel '+x]),p.level)}</select></div><div class="field"><label>Disponibilidad</label><select id="new-available">${option([['yes','Disponible'],['no','En pausa']],p.available?'yes':'no')}</select></div><div class="field"><label>Llegada prevista (opcional)</label><input type="time" id="new-from" value="${html(p.from)}"></div><div class="field"><label>Salida prevista (opcional)</label><input type="time" id="new-until" value="${html(p.until)}"></div></div><div class="modal-actions"><button class="btn" data-act="close">Cancelar</button><button class="btn primary" data-act="save-player">Guardar jugador</button></div></div></div>`;
}
function divisionModal(){if(s.editingDivision===null)return '';const d=s.editingDivision?D(s.editingDivision):{name:'',gender:'open',category:'open',strategy:'mixed'};
 return `<div class="modal-backdrop" role="dialog" aria-modal="true" aria-label="Editar competición"><div class="modal"><div class="eyebrow">Categorías simultáneas</div><h2>${s.editingDivision?'Editar competición':'Nueva competición'}</h2><div class="field"><label>Nombre</label><input id="div-name" maxlength="45" value="${html(d.name)}" placeholder="Ej. Masculino Oro"></div><div class="option-grid"><div class="field"><label>Modalidad de género</label><select id="div-gender">${option(genderOptions,d.gender)}</select></div><div class="field"><label>Nivel admitido</label><select id="div-category">${option(categoryOptions,d.category)}</select></div></div><div class="field"><label>Prioridad de emparejamiento</label><select id="div-strategy">${option(stratOptions,d.strategy)}</select></div><div class="notice" style="margin-top:12px">Una competición se puede asociar a una o varias pistas. Los cambios solo afectarán los partidos que todavía no hayan comenzado.</div><div class="modal-actions"><button class="btn" data-act="close">Cancelar</button><button class="btn primary" data-act="save-division">Guardar competición</button></div></div></div>`;
}
function liveView(){const tabs=[['courts','▦ Pistas'],['divisions','◈ Competiciones'],['players','♙ Jugadores'],['compat','♡ Compatibilidad'],['ranking','▥ Clasificación'],['history','◷ Historial'],['summary','▤ Resumen'],['excel','↓ Excel y datos']];
 const group=(label,ids)=>`<div class="nav-group"><span class="nav-label">${label}</span>${tabs.filter(([id])=>ids.includes(id)).map(([id,name])=>`<button class="${s.tab===id?'active':''}" aria-pressed="${s.tab===id}" data-act="tab" data-tab="${id}">${name}</button>`).join('')}</div>`;
 return `<label class="mobile-workspace-view">Sección de la jornada<select id="workspace-view">${option(tabs.map(([id,name])=>[id,name.replace(/^[^A-Za-zÁÉÍÓÚÑ]+/,'')]),s.tab)}</select></label><nav class="workspace-nav" aria-label="Secciones del organizador">${group('ORGANIZAR',['courts','players','divisions'])}${group('ANALIZAR',['compat','ranking','history'])}${group('FINALIZAR',['summary','excel'])}</nav>${s.tab==='courts'?courtsView():s.tab==='divisions'?divisionsView():s.tab==='players'?playersView():s.tab==='compat'?compatibilityView():s.tab==='ranking'?rankingView():s.tab==='excel'?excelView():s.tab==='summary'?summaryView():historyView()}<div class="workspace-footer"><a class="btn" href="index.html#guia-uso">? Manual para principiantes</a>${savedIndicator()}<div class="toolbar"><button class="btn" data-act="export-xlsx">↓ Excel</button><button class="btn danger sm" data-act="restart">Nueva jornada</button></div></div>${playerModal()}${divisionModal()}`;
}
function persist(){try{localStorage.setItem(STORE,JSON.stringify({...s,notice:''}));storageOk=true;lastSavedAt=nowISO();}catch(err){storageOk=false;}}
function labelFields(){host.querySelectorAll('input,select').forEach((input,index)=>{if(!input.id)input.id='americano-field-'+index;const label=input.closest('.field')?.querySelector('label');if(label)label.htmlFor=input.id;if(!label&&!input.hasAttribute('aria-label')&&input.dataset.field){const names={name:'Nombre',gender:'Género de inscripción',category:'Categoría',level:'Nivel',from:'Hora de llegada',until:'Hora de salida'};input.setAttribute('aria-label',(names[input.dataset.field]||input.dataset.field)+' · participante '+(Number(input.dataset.entry)+1));}});}
function render(){syncLifecycle();persist();host.innerHTML=(s.notice?`<div class="toast" role="status">${html(s.notice)}</div>`:'')+(!storageOk?'<div class="storage-warning" role="alert">⚠ Este navegador no permite guardar esta jornada. Descarga una copia de seguridad JSON desde «Excel y datos».</div>':'')+(s.phase==='setup'?setupView():liveView());labelFields();}
host.addEventListener('input',ev=>{
 const t=ev.target;
 if(t.dataset.entry!==undefined){const x=s.setup.entries[Number(t.dataset.entry)];if(x){x[t.dataset.field]=t.dataset.field==='level'?Number(t.value):t.value;persist();}}
 if(t.dataset.setupDivision!==undefined){const d=s.setup.divisions.find(d=>d.id===Number(t.dataset.setupDivision));if(d){d[t.dataset.field]=t.value;persist();}}
 if(t.dataset.score!==undefined){const c=s.courts.find(c=>c.id===Number(t.dataset.score));if(c?.match){c.match[t.dataset.side]=t.value;persist();}}
});
host.addEventListener('change',ev=>{
 const t=ev.target;
 if(t.id==='setup-start'){s.setup.startLocal=t.value;persist();}
 if(t.id==='setup-end'){s.setup.endLocal=t.value;persist();}
 if(t.dataset.setupCourt!==undefined){s.setup.courtDivisions[Number(t.dataset.setupCourt)]=Number(t.value);persist();}
 if(t.dataset.courtDiv!==undefined){const c=s.courts.find(c=>c.id===Number(t.dataset.courtDiv));if(c&&!c.match){c.divisionId=Number(t.value);if(s.auto)fill();s.notice='Pista reasignada. Los partidos anteriores permanecen guardados.';render();}}
 if(s.sessionEndedAt&&t.id==='live-auto'){render();return;}
 if(t.id==='live-auto'){s.auto=t.checked;if(s.auto)fill();s.notice=s.auto?'Asignación automática activada.':'Asignación automática desactivada.';render();}
 if(t.id==='live-duration'){s.duration=Number(t.value);s.notice='Duración actualizada para futuros partidos.';render();}
 if(t.id==='workspace-view'){s.tab=t.value;history.replaceState(null,'','#'+(tabHashes[s.tab]||'pistas'));render();}
 if(t.id==='compat-filter'){s.compatFilter=t.value;s.inspect=[0,0];render();}
 if(t.id==='inspect-a'){s.inspect[0]=Number(t.value);render();}
 if(t.id==='inspect-b'){s.inspect[1]=Number(t.value);render();}
 if(t.id==='rank-filter'){s.rankingFilter=t.value;render();}
 if(t.id==='rank-sort'){s.rankSort=t.value;render();}
});
host.addEventListener('change',async ev=>{
 if(ev.target.id!=='restore-file')return;
 const file=ev.target.files?.[0];if(!file)return;
 try{
  if(file.size>5*1024*1024)throw new Error('El archivo supera los 5 MB.');
  const backup=JSON.parse(await file.text());
  const data=validateBackup(backup);
  if(!window.confirm(`¿Recuperar la copia del ${new Date(backup.createdAt||Date.now()).toLocaleDateString('es-ES')}? Esto reemplazará la jornada que tienes abierta en este navegador.`))return;
  s=Object.assign(fresh(),data,{editing:null,editingDivision:null,notice:'Copia recuperada correctamente. Revisa los partidos y participantes antes de continuar.'});
  writeEvent('Jornada restaurada desde copia de seguridad.');render();
 }catch(error){s.notice='No fue posible recuperar la copia: '+(error.message||error);render();}
});
host.addEventListener('click',ev=>{
 const b=ev.target.closest('[data-act]');if(!b)return;
 const a=b.dataset.act,id=Number(b.dataset.id);s.notice='';
 if(a==='less-courts')adjustCourts(s.setup.courtCount-1);
 if(a==='more-courts')adjustCourts(s.setup.courtCount+1);
 if(a==='less-count')adjustCount(s.setup.count-1);
 if(a==='more-count')adjustCount(s.setup.count+1);
 if(a==='back')s.step=Math.max(1,s.step-1);
 if(a==='next')s.step=Math.min(5,s.step+1);
 if(a==='prefill')s.setup.entries.forEach((x,i)=>x.name=samples[i]||'Jugador '+(i+1));
 if(a==='clear-names')s.setup.entries.forEach(x=>x.name='');
 if(a==='add-setup-division'){const div=newDivision();div.name='Competición '+div.id;s.setup.divisions.push(div);}
 if(a==='remove-setup-division'){
  if(s.setup.divisions.length>1){s.setup.divisions=s.setup.divisions.filter(d=>d.id!==id);s.setup.courtDivisions=s.setup.courtDivisions.map(x=>x===id?s.setup.divisions[0].id:x);}
 }
 if(a==='start'){start();}
 if(a==='demo')start(true);
 if(a==='tab'){s.tab=b.dataset.tab;history.replaceState(null,'','#'+(tabHashes[s.tab]||'pistas'));}
 if(s.sessionEndedAt&&!['tab','export-xlsx','backup-json','restore-json','inspect','close','restart'].includes(a)){s.notice='Esta jornada está cerrada. Consulta el resumen o exporta el Excel.';render();return;}
 if(a==='backup-json'){try{exportBackup();s.notice='Copia de seguridad descargada. Consérvala para restaurar esta jornada.';}catch(error){s.notice='No se pudo descargar la copia: '+error.message;}}
 if(a==='restore-json'){host.querySelector('#restore-file')?.click();return;}
 if(a==='export-xlsx'){try{if(!window.AmericanoExcel)throw new Error('El módulo Excel no está disponible.');const result=window.AmericanoExcel.download(s);s.notice='Excel generado: '+result.fileName+'. Revisa la carpeta Descargas de tu navegador.';}catch(err){s.notice='No se pudo generar el Excel: '+(err?.message||err);}}
 if(a==='end-session'&&!s.manualEndRequested&&!s.sessionEndedAt){
  if(window.confirm(`¿Cerrar la jornada ahora? Se detendrán las nuevas asignaciones. Los ${gameCount()} partidos que están jugando podrán terminar normalmente.`)){
   s.manualEndRequested=true;s.endReason='Cierre manual del organizador';writeEvent('El organizador ordenó el cierre: sin nuevos partidos.');syncLifecycle();
   s.notice=gameCount()?'Cierre solicitado. Registra los últimos resultados antes de obtener el resumen definitivo.':'Jornada finalizada: ya puedes consultar el resumen.';
  }
 }

 if(a==='add-court'){const c={id:s.nextCourt++,divisionId:s.divisions[0]?.id||0,match:null,closing:false,delayed:false};s.courts.push(c);if(s.auto&&s.divisions.length===1)fill();writeEvent(`Se añadió la pista ${c.id}.`);s.notice=s.divisions.length>1?'Pista añadida. Selecciona primero la competición y se asignará el partido.':'Pista añadida.';}
 if(a==='remove-court'){const c=s.courts.find(c=>c.id===id);if(c){if(c.match){c.closing=true;s.notice=`La pista ${id} se retirará al terminar su partido.`;}else{s.courts=s.courts.filter(x=>x!==c);s.notice=`Pista ${id} retirada.`;}writeEvent(s.notice);}}
 if(a==='keep-court'){const c=s.courts.find(c=>c.id===id);if(c){c.closing=false;s.notice='Se canceló el retiro de la pista.';}}
 if(a==='delay'){const c=s.courts.find(c=>c.id===id);if(c){c.delayed=!c.delayed;s.notice='Estado de retraso actualizado; los jugadores siguen bloqueados.';}}
 if(a==='finish')finish(s.courts.find(c=>c.id===id));
 if(a==='fill'){const n=fill();s.notice=n?`${n} partido(s) asignado(s) a pistas disponibles.`:'No hay pistas y jugadores elegibles suficientes en las competiciones asignadas.';}
 if(a==='assign'){const c=s.courts.find(c=>c.id===id);s.notice=assign(c)?'Nuevo partido asignado.':!canAssign()?'La jornada no admite más asignaciones por su horario o por cierre.':availableMessage(D(c?.divisionId));}
 if(a==='add-player')s.editing=0;
 if(a==='edit-player')s.editing=id;
 if(a==='add-division')s.editingDivision=0;
 if(a==='edit-division')s.editingDivision=id;
 if(a==='close'){s.editing=null;s.editingDivision=null;}
 if(a==='delete-division'){
  const refs=s.courts.filter(c=>c.divisionId===id);
  if(s.divisions.length>1&&!refs.length){s.divisions=s.divisions.filter(d=>d.id!==id);s.notice='Competición eliminada; su historial sigue guardado.';}
 }
 if(a==='save-division'){
  const name=host.querySelector('#div-name')?.value.trim();const gender=host.querySelector('#div-gender')?.value,category=host.querySelector('#div-category')?.value,strategy=host.querySelector('#div-strategy')?.value;
  if(!name)s.notice='Escribe el nombre de la competición.';
  else if(s.divisions.some(d=>d.name.toLowerCase()===name.toLowerCase()&&d.id!==s.editingDivision))s.notice='Ya existe una competición con ese nombre.';
  else{if(s.editingDivision){Object.assign(D(s.editingDivision),{name,gender,category,strategy});}
    else{s.divisions.push({id:s.nextDivision++,name,gender,category,strategy});}
    s.editingDivision=null;if(s.auto)fill();s.notice='Competición guardada. Asigna una pista libre para disputar sus partidos.';}
 }
 if(a==='save-player'){
  const name=host.querySelector('#new-name')?.value.trim(),gender=host.querySelector('#new-gender')?.value,category=host.querySelector('#new-category')?.value,level=Number(host.querySelector('#new-level')?.value),available=host.querySelector('#new-available')?.value==='yes',from=host.querySelector('#new-from')?.value||'',until=host.querySelector('#new-until')?.value||'';
  if(!name)s.notice='Escribe el nombre del jugador.';
  else if(s.players.some(p=>p.name.toLowerCase()===name.toLowerCase()&&p.id!==s.editing))s.notice='Hay otro participante con ese nombre.';
  else if(from&&until&&minute(from)>=minute(until))s.notice='La salida debe ser posterior a la llegada.';
  else{if(s.editing){const p=P(s.editing);if(p.level!==level)p.rating+=(level-p.level)*26;Object.assign(p,{name,gender,category,level,available,from,until});if(available){p.left=false;p.pendingExit=false;}}
   else s.players.push(createPlayer({name,gender,category,level,available,from,until}));
   s.editing=null;if(s.auto)fill();s.notice='Jugador guardado. El cambio afecta solamente futuras asignaciones.';}
 }
 if(a==='toggle-player'){const p=P(id);if(p){p.available=!p.available;if(p.available){p.left=false;p.pendingExit=false;if(s.auto)fill();}s.notice=p.available?`${p.name} está disponible.`:`${p.name} queda fuera de nuevas asignaciones.`;}}
 if(a==='exit-player'){const p=P(id);if(p&&!p.left){p.available=false;if(occupied().has(id)){p.pendingExit=true;s.notice=`${p.name} saldrá cuando termine su partido actual.`;}else{p.left=true;s.notice=`${p.name} se retiró; se conserva su historial.`;}}}
 if(a==='inspect')s.inspect=[Number(b.dataset.a),Number(b.dataset.b)];
 if(a==='restart'){
  if(window.confirm('¿Empezar una jornada nueva? Se reemplazará la jornada actual en este navegador. Antes, descarga el Excel final y una copia JSON si deseas recuperarla.')){s=fresh();s.notice='Puedes configurar una jornada nueva.';}
 }
 render();
});
window.addEventListener('hashchange',()=>{const tab=requestedTab();if(s.phase==='live'&&tab){s.tab=tab;render();}});
render();
setInterval(()=>{
 if(s.phase!=='live'||s.sessionEndedAt)return;
 const wasState=sessionState(),wasEnded=!!s.sessionEndedAt;
 syncLifecycle();
 const newlyAssigned=canAssign()&&s.auto?fill():0;
 let delayed=false;
 for(const c of s.courts){if(c.match?.startedAt&&!c.delayed&&Date.now()-Date.parse(c.match.startedAt)>s.duration*60000){c.delayed=true;delayed=true}}
 if(wasState!==sessionState()||wasEnded!==!!s.sessionEndedAt||newlyAssigned||delayed)render();
},3000);
})();
