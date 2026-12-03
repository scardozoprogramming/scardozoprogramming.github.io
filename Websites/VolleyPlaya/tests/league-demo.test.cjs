const {test}=require('node:test');
const assert=require('node:assert/strict');
const fs=require('node:fs');
const path=require('node:path');
const vm=require('node:vm');
const C=require('../site/league-core.js');
const D=require('../site/league-demo.js');

for(const scenario of ['inicio','paralelo','equipos','final'])test('practice example '+scenario+' follows league rules and contains a completed jornada',()=>{
 const db=D.create(scenario);assert.doesNotThrow(()=>C.validateDatabase(db));assert.equal(db.clubs.length,4);assert.equal(db.clubs[0].pairs.length,4);assert.equal(db.clubs[2].pairs.length,3);assert.equal(db.encounters.length,2);assert(C.summary(db.encounters[0]).complete);const e=db.encounters.find(e=>e.id===db.active);
 if(scenario==='inicio'){assert.equal(e.currentMatch,0);assert.deepEqual(C.activeSet(e).score,[6,0]);C.point(e,0);assert.equal(C.pendingChange(C.activeSet(e)),7);}
 if(scenario==='paralelo'){assert.deepEqual(e.matches[0].sets[0].score,[6,4]);assert.deepEqual(e.matches[1].sets[0].score,[12,9]);assert.equal(e.matches[0].winner,null);assert.equal(e.matches[1].winner,null);}
 if(scenario==='equipos'){assert.equal(e.currentMatch,3);assert(C.activeMatch(e).team);assert.deepEqual(C.matchWins(C.activeMatch(e)),[1,1]);assert.equal(C.activeSet(e).target,15);assert.deepEqual(C.activeSet(e).lineups[0],db.clubs[0].pairs[2]);assert.deepEqual(C.activeSet(e).confirmed,[5]);C.point(e,0);assert.equal(C.pendingChange(C.activeSet(e)),10);}
 if(scenario==='final'){assert(C.summary(e).complete);assert.deepEqual(C.summary(e).wins,[4,3]);assert.equal(C.statistics(e,0).played,7);assert(C.statistics(e,0).pointsFor>0);}
});
test('restarting a practice example regenerates independent fictional data',()=>{
 const first=D.create();C.substitute(first.encounters[1],0,0,'Gala');first.clubs[0].name='Changed';const next=D.create();assert.equal(next.clubs[0].name,'Arena Azul');assert.deepEqual(C.activeSet(next.encounters[1]).lineups[0],['Alba','Bruno']);assert.throws(()=>D.create('other'));
});
function fixture(raw){
 const elements=new Map();const get=id=>{if(!elements.has(id))elements.set(id,{value:id==='leagueDemoScenario'?'inicio':'',checked:false,hidden:false,disabled:false,dataset:{},textContent:'',innerHTML:'',handlers:{},addEventListener(type,fn){this.handlers[type]=fn;},setAttribute(name,value){this[name]=value;},querySelectorAll(){return[];}});return elements.get(id);};
 const draft=[get('draftName'),get('leagueOptional'),get('leagueClubA'),get('leagueClubB')];draft[0].value='Equipo sin guardar';draft[1].checked=true;draft[2].value='real-A';draft[3].value='real-B';get('leagueClubForm').reset=()=>draft.forEach(el=>{el.value='';el.checked=false;});
 const club=id=>({id,name:'Real '+id,pairs:[['a'+id,'b'+id],['c'+id,'d'+id],['e'+id,'f'+id]]});const encounter=C.createEncounter(club('A'),club('B'));C.point(encounter,0);const initial=raw||JSON.stringify({version:1,clubs:encounter.clubs,encounters:[encounter],active:encounter.id});const storage=new Map([['volley-beach-league-v1',initial]]),writes=[];let confirms=0;
 const context={window:null,document:{getElementById:get,querySelectorAll:()=>draft},localStorage:{getItem:key=>storage.get(key)||null,setItem(key,value){storage.set(key,value);writes.push(key);}},confirm:()=>{confirms++;return true;},console,Date};context.window=context;context.BeachLeague=C;context.BeachLeagueDemo=D;
 let source=fs.readFileSync(path.join(__dirname,'../site/league.js'),'utf8');const marker='setModeControls();renderClubs();render();if(current())notice(';assert(source.includes(marker));source=source.replace(marker,`window.testing={togglePractice,resetPractice,act,current,state:()=>({db,undo,demo,scoreDrafts})};render=()=>save();renderClubs=()=>{};${marker}`);vm.createContext(context);vm.runInContext(source,context);return {api:context.testing,get,storage,writes,draft,confirms:()=>confirms};
}
test('practice scoring, new clubs and reset never write to real storage; exit restores data, undo and draft',()=>{
 const f=fixture(),{api,get}=f;api.act(()=>C.point(api.current(),1));const original=f.storage.get('volley-beach-league-v1'),real=JSON.stringify(api.state().db),writes=f.writes.length;assert.equal(api.state().undo.length,1);
 api.togglePractice();assert(api.state().demo);assert(get('leagueExport').disabled);assert(get('leagueImport').disabled);api.act(()=>C.point(api.current(),0));api.state().db.clubs.push({id:'extra',name:'Practice only',pairs:[]});get('leagueDemoScenario').value='equipos';api.resetPractice();assert.equal(f.writes.length,writes);assert.equal(f.storage.get('volley-beach-league-v1'),original);assert.equal(api.current().currentMatch,3);assert.equal(api.state().undo.length,0);
 api.togglePractice();assert(!api.state().demo);assert.equal(JSON.stringify(api.state().db),real);assert.equal(api.state().undo.length,1);assert.equal(f.storage.get('volley-beach-league-v1'),original);assert.equal(f.draft[0].value,'Equipo sin guardar');assert(f.draft[1].checked);assert.equal(f.draft[2].value,'real-A');assert(!get('leagueReserve').hidden);assert(!get('leagueExport').disabled);
});
test('reload during practice resumes the real league and discards all practice changes',()=>{
 const f=fixture();const initial=f.storage.get('volley-beach-league-v1');f.api.togglePractice();f.api.act(()=>C.point(f.api.current(),0));const reload=fixture(f.storage.get('volley-beach-league-v1'));assert(!reload.api.state().demo);assert.equal(JSON.stringify(reload.api.state().db),initial);assert.equal(C.activeSet(reload.api.current()).score[0],1);
});
test('backup controls reject practice actions and an in-flight import cannot cross a mode switch',async()=>{
 const f=fixture();const before=f.storage.get('volley-beach-league-v1');let resolveFile;const pending=f.get('leagueImport').handlers.change({target:{files:[{size:100,text:()=>new Promise(resolve=>resolveFile=resolve)}],value:'copy'}});f.api.togglePractice();f.api.togglePractice();resolveFile(before);await pending;assert.equal(f.confirms(),0);assert.equal(f.storage.get('volley-beach-league-v1'),before);
 f.api.togglePractice();f.get('leagueExport').handlers.click();await f.get('leagueImport').handlers.change({target:{value:'copy',files:[]}});assert.equal(f.confirms(),0);assert.equal(f.storage.get('volley-beach-league-v1'),before);
});

test('manual scores in practice do not replace real results or unsaved real set entries',()=>{
 const f=fixture(),{api,get}=f;const key=api.current().id+':0';api.state().scoreDrafts.set(key,[['12','9'],['',''],['','']]);const before=f.storage.get('volley-beach-league-v1');api.togglePractice();get('leagueDemoScenario').value='paralelo';api.resetPractice();api.act(()=>C.recordScores(api.current(),1,[[21,18],[21,19],null]));assert.equal(f.storage.get('volley-beach-league-v1'),before);api.togglePractice();assert.deepEqual(api.state().scoreDrafts.get(key),[['12','9'],['',''],['','']]);assert.equal(f.storage.get('volley-beach-league-v1'),before);
});

test('team pair order is saved in real leagues and practice order does not replace it',()=>{
 const f=fixture(),{api}=f;api.act(()=>C.moveTeamPair(api.current(),0,2,0));const original=f.storage.get('volley-beach-league-v1'),order=C.copy(api.current().matches[3].sets.map(s=>s.lineups[0]));api.togglePractice();api.act(()=>C.moveTeamPair(api.current(),0,1,0));assert.equal(f.storage.get('volley-beach-league-v1'),original);api.togglePractice();assert.deepEqual(api.current().matches[3].sets.map(s=>s.lineups[0]),order);const reload=fixture(f.storage.get('volley-beach-league-v1'));assert.deepEqual(reload.api.current().matches[3].sets.map(s=>s.lineups[0]),order);
});
