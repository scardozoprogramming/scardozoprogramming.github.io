const {test}=require('node:test');
const assert=require('node:assert/strict');
const fs=require('node:fs');
const path=require('node:path');
const {STORAGE_KEY,createController}=require('../site/theme.js');

function fixture(initial){
  const data=new Map([['volley-language','en'],['volley-beach-league-v1','{"score":"21–19"}']]);
  if(initial!==undefined)data.set(STORAGE_KEY,initial);
  const writes=[],applied=[];
  const storage={getItem:key=>data.get(key)??null,setItem(key,value){writes.push([key,value]);data.set(key,value);}};
  const controller=createController({storage,apply:value=>applied.push(value)});
  return{data,writes,applied,storage,controller};
}
test('new pages use day mode until a valid appearance preference is saved',()=>{
  for(const initial of [undefined,'invalid','dark','']){const f=fixture(initial);assert.equal(f.controller.getTheme(),'day');assert.deepEqual(f.applied,['day']);assert.deepEqual(f.writes,[]);}
});
test('night preference survives a new page without changing scores or the language',()=>{
  const f=fixture();assert(f.controller.setTheme('night'));assert.equal(f.data.get(STORAGE_KEY),'night');assert.equal(f.data.get('volley-language'),'en');assert.equal(f.data.get('volley-beach-league-v1'),'{"score":"21–19"}');
  const next=[];const anotherPage=createController({storage:f.storage,apply:value=>next.push(value)});assert.equal(anotherPage.getTheme(),'night');assert.deepEqual(next,['night']);assert(f.writes.every(([key])=>key===STORAGE_KEY));
  anotherPage.setTheme('day');assert.equal(f.data.get(STORAGE_KEY),'day');
});
test('invalid theme actions leave the selected appearance and saved data intact',()=>{
  const f=fixture('night');for(const value of [null,undefined,'','light',0,'night extra'])assert.equal(f.controller.setTheme(value),false);assert.equal(f.controller.getTheme(),'night');assert.deepEqual(f.writes,[]);assert.deepEqual(f.applied,['night']);
});
test('unavailable browser storage does not prevent appearance changes',()=>{
  const applied=[];const controller=createController({storage:{getItem(){throw Error('blocked');},setItem(){throw Error('full');}},apply:value=>applied.push(value)});assert.equal(controller.getTheme(),'day');assert(controller.setTheme('night'));assert.equal(controller.getTheme(),'night');assert.deepEqual(applied,['day','night']);
});
test('another open page can apply an appearance storage event without writing back',()=>{
  const f=fixture('day');f.controller.restoreTheme('night');assert.equal(f.controller.getTheme(),'night');assert.deepEqual(f.writes,[]);f.controller.restoreTheme(null);assert.equal(f.controller.getTheme(),'day');assert.deepEqual(f.applied,['day','night','day']);
});
function luminance(hex){const channels=hex.match(/[a-f\d]{2}/gi).map(x=>parseInt(x,16)/255).map(v=>v<=.04045?v/12.92:((v+.055)/1.055)**2.4);return channels[0]*.2126+channels[1]*.7152+channels[2]*.0722;}
function contrast(a,b){const values=[luminance(a),luminance(b)].sort((a,b)=>b-a);return(values[0]+.05)/(values[1]+.05);}
test('night palette has readable normal text, secondary text and primary action contrast',()=>{
  const css=fs.readFileSync(path.join(__dirname,'../site/theme.css'),'utf8');const token=name=>css.match(new RegExp('--night-'+name+':(#[a-f\\d]{6})','i'))[1];
  for(const background of [token('base'),token('panel'),token('raised')]){assert(contrast(token('ink'),background)>=7);assert(contrast(token('muted'),background)>=4.5);}
  assert(contrast('#102c37','#78ddd2')>=7);assert(contrast('#102c37','#f2c65a')>=7);assert(!css.includes('filter:invert'));
});
