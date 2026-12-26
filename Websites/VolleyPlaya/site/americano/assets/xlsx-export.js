/* Americano Open Play: exportador Open XML .xlsx, sin CDN ni servidor.
 * Genera instantáneas de jornada; NO modifica ningún archivo preexistente.
 */
(function (global) {
  'use strict';
  const utf8 = new TextEncoder();
  const XML_DECL = '<?xml version="1.0" encoding="UTF-8" standalone="yes"?>';
  const xml = value => String(value ?? '').replace(/&/g, '&amp;').replace(/</g, '&lt;').replace(/>/g, '&gt;').replace(/"/g, '&quot;').replace(/'/g, '&apos;').replace(/[\u0000-\u0008\u000B\u000C\u000E-\u001F]/g, '');
  const pct = (n, denom) => denom ? n / denom : null;
  const round = (n, digits=1) => Number((Number(n)||0).toFixed(digits));
  const localDate = iso => {
    if (!iso) return '';
    const d = new Date(iso);
    return isNaN(d.getTime()) ? String(iso) : d.toLocaleString(global.VolleyI18n?.language==='en'?'en-GB':'es-ES');
  };
  const fullStamp = raw => {
    if(typeof raw!=='string' || !raw) return 'Sin registro real';
    const d=new Date(raw);
    return Number.isNaN(d.getTime())?'Sin registro real':d.toLocaleString('es-ES',{day:'2-digit',month:'2-digit',year:'numeric',hour:'2-digit',minute:'2-digit',second:'2-digit',hour12:false});
  };
  const effectiveMinutes=(start,end)=>{
    const a=typeof start==='string'?Date.parse(start):NaN,b=typeof end==='string'?Date.parse(end):NaN;
    return Number.isFinite(a)&&Number.isFinite(b)&&b>=a?round((b-a)/60000,2):null;
  };
  const clockNow=()=>new Date().toLocaleTimeString('es-ES',{hour:'2-digit',minute:'2-digit',second:'2-digit'});
  const labelGender = {f:'Femenino',m:'Masculino',mixed:'Mixto',open:'Todos contra todos'};
  const labelCategory = {bronce:'Bronce',plata:'Plata',oro:'Oro',open:'Abierto'};
  const labelStrategy = {classic:'Americano clásico',mixed:'Mixto (variedad/equilibrio)',balance:'Equilibrar niveles'};
  const name = (state,id) => state.players.find(p=>p.id===id)?.name || `Jugador ${id}`;
  const translate = value => typeof value === 'string' && global.VolleyI18n ? global.VolleyI18n.t(value) : value;
  const make = (title,headers,rows,widths) => ({title,headers,rows,widths});
  const pairKey = (a,b) => a < b ? `${a}:${b}` : `${b}:${a}`;
  function calculateStats(matches, ids){
    const stats = new Map(ids.map(id=>[id,{games:0,points:0,against:0,wins:0}]));
    for(const m of matches){
      for(const id of [...m.a,...m.b]) {
        let o=stats.get(id); if(!o){o={games:0,points:0,against:0,wins:0};stats.set(id,o)}
        const a=m.a.includes(id), scored=a?m.sa:m.sb, conceded=a?m.sb:m.sa;
        o.games++;o.points+=scored;o.against+=conceded;o.wins+=scored>conceded?1:0;
      }
    }
    return stats;
  }
  function collectPairs(matches) {
    const map=new Map();
    for(const m of matches){
      for(const [team, pts, against, expected] of [
        [m.a,m.sa,m.sb, m.expectedA], [m.b,m.sb,m.sa,m.expectedA == null?null:1-m.expectedA]
      ]){
        const k=pairKey(team[0],team[1]);
        const v=map.get(k)||{a:Math.min(...team),b:Math.max(...team),played:0,wins:0,points:0,against:0,expected:0,expectKnown:0};
        v.played++;v.wins+=pts>against?1:0;v.points+=pts;v.against+=against;
        if(expected != null && Number.isFinite(expected)){v.expected+=expected;v.expectKnown++}
        map.set(k,v);
      }
    }
    return Array.from(map.values()).sort((a,b)=>b.played-a.played||a.a-b.a||a.b-b.b);
  }
  function compatIndex(p) {
    if(!p.played || !p.expectKnown) return null;
    const d=p.played;
    return Math.max(5,Math.min(95,Math.round(50+(d/(d+4))*((p.wins/d-p.expected/p.expectKnown)*95+((p.points-p.against)/d)*1.4))));
  }
  const confidence = n=>n>=6?'Alta':n>=3?'Media':'Baja';
  const status = (p,s) => {
    const c=s.courts.find(c=>c.match && [...c.match.a,...c.match.b].includes(p.id));
    if(c)return `Jugando en pista ${c.id}${p.pendingExit?' · salida pendiente':''}`;
    if(p.left)return 'Retirado';
    if(!p.available)return 'En pausa';
    if((p.from && p.from > clockNow().slice(0,5)) || (p.until && p.until <= clockNow().slice(0,5)))return 'Fuera de horario';
    return 'Disponible';
  };
  function sheetsForJornada(s){
    const matches = (s.history||[]).slice().reverse();
    const players = s.players||[], divisions = s.divisions||[], courts=s.courts||[];
    const globalStats=calculateStats(matches,players.map(p=>p.id));
    const currentIds=new Set(courts.flatMap(c=>c.match?[...c.match.a,...c.match.b]:[]));
    const sessionId=s.sessionId || 'Jornada previa';
    const started=localDate(s.sessionStartedAt);
    const exportDate=localDate(new Date().toISOString());
    const sheetList=[];
    sheetList.push(make('Resumen',['Indicador','Valor','Descripción'],[
      ['Jornada ID',sessionId,'Identificador de esta jornada'],
      ['Iniciada',started,'Fecha y hora de inicio registrada en el navegador'],
      ['Exportación',exportDate,'Copia puntual, no sincronización'],
      ['Estado','Instantánea','No incluye cambios posteriores a la descarga'],
      ['Jugadores inscritos',players.length,'Incluye retirados y pausados'],
      ['Jugadores disponibles',players.filter(p=>status(p,s)==='Disponible').length,'No están ocupados en pista'],
      ['Jugadores ocupados',currentIds.size,'Reservados hasta finalizar el partido'],
      ['Competiciones activas',divisions.length,'Simultáneas dentro de una jornada'],
      ['Pistas existentes',courts.length,'Incluye las pendientes de cierre'],
      ['Partidos finalizados',matches.length,'Historial con resultado'],
      ['Partidos en curso',courts.filter(c=>c.match).length,'Marcadores no confirmados'],
      ['Minutos por partido',s.duration||15,'Duración orientativa; los minutos efectivos se calculan en Partidos'],
      ['Asignación automática',s.auto?'Sí':'No','Solo cuando hay pista y jugadores elegibles'],
      ['Inicio previsto de jornada',fullStamp(s.sessionPlannedStart),'Hora definida por el organizador'],
      ['Fin previsto de jornada',fullStamp(s.sessionPlannedEnd),'No se asignan nuevos partidos a partir de esta hora'],
      ['Inicio efectivo',fullStamp(s.sessionActivatedAt),'Comienzo efectivo del horario del evento'],
      ['Finalización efectiva',s.sessionEndedAt?fullStamp(s.sessionEndedAt):'Pendiente','Se registra cuando acaban los últimos partidos'],
      ['Estado',s.sessionEndedAt?'Finalizada':s.manualEndRequested?'Cierre en curso':'Abierta','Estado de cierre del evento'],
      ['Motivo de cierre',s.endReason||'—','Automático o indicado por el organizador'],
      ['Duración efectiva (min)',effectiveMinutes(s.sessionActivatedAt||s.sessionStartedAt,s.sessionEndedAt)||null,'Tiempo transcurrido registrado'],
      ['Nota de conservación','Descarga este archivo antes de reiniciar','El Excel es una copia, no una importación de la jornada']
    ],[26,36,65]));
    sheetList.push(make('Jugadores',[
      'ID','Nombre','Género','Categoría','Nivel inicial 1-5','Índice de nivel actual','Llegada prevista','Salida prevista','Estado','Disponible','Retirado','Partidos','Victorias','% victorias','Puntos a favor','Puntos en contra','Diferencia','Puntos por partido','Descansos estimados'
    ],players.map(p=>{const st=globalStats.get(p.id)||{games:0,points:0,against:0,wins:0};return [
      p.id,p.name,labelGender[p.gender]||p.gender,labelCategory[p.category]||p.category,p.level,round(p.rating,1),p.from||'',p.until||'',status(p,s),p.available?'Sí':'No',p.left?'Sí':'No',st.games,st.wins,pct(st.wins,st.games),st.points,st.against,st.points-st.against,st.games?round(st.points/st.games,2):null,p.rests||0
    ]}),[9,25,15,15,21,22,19,19,25,14,12,12,12,15,16,17,14,20,23]));
    sheetList.push(make('Competiciones',[
      'ID','Nombre','Modalidad de género','Categoría admitida','Estrategia','Pistas actuales','Partidos finalizados','Partidos en curso'
    ],divisions.map(d=>[d.id,d.name,labelGender[d.gender]||d.gender,labelCategory[d.category]||d.category,labelStrategy[d.strategy]||d.strategy,courts.filter(c=>c.divisionId===d.id).map(c=>c.id).join(', '),matches.filter(m=>m.divisionId===d.id).length,courts.filter(c=>c.divisionId===d.id&&c.match).length]),[9,28,25,24,30,22,23,22]));
    sheetList.push(make('Pistas',[
      'Pista','Competición','Situación','Partido activo ID','Fecha y hora de asignación','Equipo A','Equipo B','Retiro pendiente','Retrasada'
    ],courts.map(c=>[c.id,divisions.find(d=>d.id===c.divisionId)?.name||'',c.closing?'Cierre pendiente':c.match?(c.delayed?'Retrasada':'Jugando'):'Libre',c.match?.id??null,c.match?fullStamp(c.match.startedAt):'',c.match?.a.map(id=>name(s,id)).join(' + ')||'',c.match?.b.map(id=>name(s,id)).join(' + ')||'',c.closing?'Sí':'No',c.delayed?'Sí':'No']),[10,28,22,19,17,38,38,20,16]));
    sheetList.push(make('Partidos',[
      'Partido ID','Pista','Competición ID','Competición','Modalidad','Categoría','Fecha y hora de asignación','Fecha y hora de finalización','Duración min','Equipo A - J1','Equipo A - J2','Equipo B - J1','Equipo B - J2','Puntos A','Puntos B','Ganador','Diferencia','Probabilidad estimada A'
    ],matches.map(m=>[m.id,m.court,m.divisionId,m.divisionName||'',labelGender[m.gender]||m.gender,labelCategory[m.category]||m.category,fullStamp(m.startedAt),fullStamp(m.endedAt),effectiveMinutes(m.startedAt,m.endedAt),name(s,m.a[0]),name(s,m.a[1]),name(s,m.b[0]),name(s,m.b[1]),m.sa,m.sb,m.sa>m.sb?'Equipo A':'Equipo B',m.sa-m.sb,m.expectedA??null]),[13,9,17,28,20,15,12,12,17,23,23,23,23,14,14,14,14,24]));
    sheetList.push(make('En curso',[
      'Partido ID','Pista','Competición','Fecha y hora de asignación','Equipo A - J1','Equipo A - J2','Equipo B - J1','Equipo B - J2','Marcador A (borrador)','Marcador B (borrador)','Estado de pista'
    ],courts.filter(c=>c.match).map(c=>{const m=c.match;return [m.id,c.id,m.divisionName||'',fullStamp(m.startedAt),name(s,m.a[0]),name(s,m.a[1]),name(s,m.b[0]),name(s,m.b[1]),m.sa===''?null:Number(m.sa),m.sb===''?null:Number(m.sb),c.delayed?'Retrasada':'En curso']}),[13,9,28,13,23,23,23,23,23,23,18]));
    const rankingRows=(items,scope)=>{
      const st=calculateStats(items,players.map(p=>p.id));
      return players.filter(p=>st.get(p.id)?.games).map(p=>({p,x:st.get(p.id)}))
        .sort((a,b)=>b.x.points/b.x.games-a.x.points/a.x.games||b.x.points-a.x.points)
        .map(({p,x},i)=>[i+1,scope,p.id,p.name,labelGender[p.gender]||p.gender,labelCategory[p.category]||p.category,x.games,x.wins,pct(x.wins,x.games),x.points,x.against,x.points-x.against,round(x.points/x.games,2),round(p.rating,1)]);
    };
    const rankHeaders=['Puesto','Competición / ámbito','Jugador ID','Jugador','Género','Categoría','Partidos','Victorias','% victorias','Puntos','En contra','Diferencia','Puntos por partido','Índice de nivel'];
    sheetList.push(make('Clasificacion',rankHeaders,rankingRows(matches,'General'),[11,26,12,27,16,16,13,14,16,14,16,16,21,21]));
    sheetList.push(make('Ranking categorias',rankHeaders,divisions.flatMap(d=>rankingRows(matches.filter(m=>m.divisionId===d.id),d.name)),[11,28,12,27,16,16,13,14,16,14,16,16,21,21]));
    const compatHeaders=['Ámbito','Jugador A ID','Jugador A','Jugador B ID','Jugador B','Género A','Género B','Categoría A','Categoría B','Partidos juntos','Victorias','% victorias','Puntos a favor','Puntos en contra','Diferencia media','Índice compatibilidad 0-100','Confianza'];
    const compatRows=(ms,scope)=>collectPairs(ms).map(v=>{
      const a=players.find(p=>p.id===v.a)||{},b=players.find(p=>p.id===v.b)||{};
      return [scope,v.a,a.name||'',v.b,b.name||'',labelGender[a.gender]||'',labelGender[b.gender]||'',labelCategory[a.category]||'',labelCategory[b.category]||'',v.played,v.wins,pct(v.wins,v.played),v.points,v.against,round((v.points-v.against)/v.played,2),compatIndex(v),confidence(v.played)];
    });
    sheetList.push(make('Compatibilidad',compatHeaders,[...compatRows(matches,'General'),...divisions.flatMap(d=>compatRows(matches.filter(m=>m.divisionId===d.id),d.name))],[26,16,25,16,25,18,18,17,17,21,15,17,19,19,20,28,15]));
    const rivals=new Map();
    for(const m of matches)for(const a of m.a)for(const b of m.b){const k=pairKey(a,b);const rec=rivals.get(k)||{a:Math.min(a,b),b:Math.max(a,b),played:0};rec.played++;rivals.set(k,rec)}
    sheetList.push(make('Rivales',['Jugador A ID','Jugador A','Jugador B ID','Jugador B','Enfrentamientos'],Array.from(rivals.values()).sort((a,b)=>b.played-a.played).map(x=>[x.a,name(s,x.a),x.b,name(s,x.b),x.played]),[18,25,18,25,21]));
    sheetList.push(make('Actividad',['Fecha y hora','Movimiento'],(s.events||[]).slice().reverse().map(e=>[e.timestamp?fullStamp(e.timestamp):e.time,e.message]),[17,100]));
    sheetList.push(make('Guia Excel',['Concepto','Explicación'],[
      ['Archivo de jornada','Una exportación crea un nuevo archivo .xlsx con el estado actual.'],
      ['Tiempos de partido','Asignación y finalización guardadas con el reloj real del dispositivo. Partidos históricos sin dato real se marcan Sin registro real.'],
      ['Fin de jornada','No hay nuevos partidos después del fin previsto o cierre manual; los activos pueden completarse.'],
      ['Repositorio GitHub','El archivo se descarga en tu dispositivo. No se sube ni modifica el repositorio automáticamente.'],
      ['Resultados en curso','Los resultados no finalizados se separan de los partidos oficiales.'],
      ['Puntuación individual','Cada jugador recibe todos los puntos marcados por su equipo en cada partido terminado.'],
      ['Clasificación por competición','Solo se incluyen partidos registrados dentro de esa competición.'],
      ['Porcentaje de victorias','Victorias / partidos jugados.'],
      ['Compatibilidad','Índice heurístico de 0 a 100 frente al nivel esperado; no es una garantía de victoria.'],
      ['Sin datos','Una pareja sin partidos previos no tiene índice observable de compatibilidad.'],
      ['Descansos','Número de oportunidades de emparejamiento en las que un jugador elegible no fue seleccionado.'],
      ['Edición manual','Los cambios realizados en Excel no se importan a esta versión de la página.'],
      ['Copia de seguridad','Conserva el Excel descargado por si eliminas los datos del navegador. Excel no restaura la jornada en la web.'],
      ['Privacidad','La generación se realiza dentro del navegador, sin enviar datos a un servidor externo.']
    ],[32,100]));
    if(global.VolleyI18n?.language==='en') {
      const protectedColumns={Jugadores:[1],Competiciones:[1],Pistas:[1,5,6],Partidos:[3,9,10,11,12],'En curso':[2,4,5,6,7],Clasificacion:[1,3],'Ranking categorias':[1,3],Compatibilidad:[0,2,4],Rivales:[1,3]};
      for(const sheet of sheetList){const original=sheet.title,protectedIndices=protectedColumns[original]||[];sheet.title=translate(original);sheet.headers=sheet.headers.map(translate);sheet.rows=sheet.rows.map(row=>row.map((value,index)=>protectedIndices.includes(index)||original==='Resumen'&&row[0]==='Jornada ID'&&index===1?value:translate(value)));}
    }
    return sheetList;
  }
  // ZIP clásico sin compresión: formato OpenXML válido, pequeño y sin dependencias.
  const crcTable=new Uint32Array(256);
  for(let n=0;n<256;n++){let c=n;for(let k=0;k<8;k++)c=(c&1)?(0xEDB88320^(c>>>1)):(c>>>1);crcTable[n]=c>>>0}
  function crc32(data){let c=0xFFFFFFFF;for(const b of data)c=crcTable[(c^b)&255]^(c>>>8);return (c^0xFFFFFFFF)>>>0}
  function u16(arr,n){arr.push(n&255,(n>>>8)&255)}
  function u32(arr,n){arr.push(n&255,(n>>>8)&255,(n>>>16)&255,(n>>>24)&255)}
  function concat(chunks){const out=new Uint8Array(chunks.reduce((t,c)=>t+c.length,0));let pos=0;for(const ch of chunks){out.set(ch,pos);pos+=ch.length}return out}
  function zip(entries) {
    const chunks=[],central=[];let offset=0;
    const now=new Date(),dosTime=((now.getHours()&31)<<11)|((now.getMinutes()&63)<<5)|((now.getSeconds()/2)&31);
    const dosDate=(((now.getFullYear()-1980)&127)<<9)|(((now.getMonth()+1)&15)<<5)|(now.getDate()&31);
    for(const entry of entries){
      const filename=utf8.encode(entry.path),data=typeof entry.content==='string'?utf8.encode(entry.content):entry.content;
      const crc=crc32(data),len=data.length;
      const h=[];u32(h,0x04034b50);u16(h,20);u16(h,0x0800);u16(h,0);u16(h,dosTime);u16(h,dosDate);u32(h,crc);u32(h,len);u32(h,len);u16(h,filename.length);u16(h,0);
      chunks.push(new Uint8Array(h),filename,data);
      const c=[];u32(c,0x02014b50);u16(c,20);u16(c,20);u16(c,0x0800);u16(c,0);u16(c,dosTime);u16(c,dosDate);u32(c,crc);u32(c,len);u32(c,len);u16(c,filename.length);u16(c,0);u16(c,0);u16(c,0);u16(c,0);u32(c,0);u32(c,offset);
      central.push(new Uint8Array(c),filename);offset+=h.length+filename.length+len;
    }
    const cSize=central.reduce((t,c)=>t+c.length,0),footer=[];
    u32(footer,0x06054b50);u16(footer,0);u16(footer,0);u16(footer,entries.length);u16(footer,entries.length);u32(footer,cSize);u32(footer,offset);u16(footer,0);
    return concat([...chunks,...central,new Uint8Array(footer)]);
  }
  function colLetter(i){let x=i+1,n='';while(x){x--;n=String.fromCharCode(65+x%26)+n;x=Math.floor(x/26)}return n}
  const percentHeaders = /^(% victorias|Probabilidad estimada A|Win %|Wins %|Estimated probability A)$/i;
  function sheetXml(sheet) {
    const lastCol=colLetter(sheet.headers.length-1),lastRow=sheet.rows.length+4;
    const row=(values,r,kind)=>`<row r="${r}"${kind==='title'?' ht="33" customHeight="1"':kind==='header'?' ht="28" customHeight="1"':''}>`+
      values.map((v,i)=>{
        if(v===null||v===undefined)return '';
        const address=colLetter(i)+r;
        const style=kind==='title'?2:kind==='header'?1:percentHeaders.test(sheet.headers[i])?4:typeof v==='number'?3:0;
        return typeof v==='number'&&Number.isFinite(v)?`<c r="${address}" s="${style}"><v>${v}</v></c>`:`<c r="${address}" s="${style}" t="inlineStr"><is><t xml:space="preserve">${xml(v)}</t></is></c>`;
      }).join('')+'</row>';
    const titleRow=row([`${sheet.titlePrefix || 'AMERICANO OPEN PLAY'} · ${sheet.title}`],1,'title');
    const subtitle=row([`Exportación de jornada · ${new Date().toLocaleString('es-ES')} · ${sheet.rows.length} registros`],2,'subtitle');
    const headings=row(sheet.headers,4,'header');
    const rows=sheet.rows.map((cells,i)=>row(cells,i+5,'data')).join('');
    const cols='<cols>'+sheet.headers.map((h,i)=>`<col min="${i+1}" max="${i+1}" width="${Math.max(12,Math.min(85,sheet.widths?.[i]||String(h).length+4))}" customWidth="1"/>`).join('')+'</cols>';
    return XML_DECL+`<worksheet xmlns="http://schemas.openxmlformats.org/spreadsheetml/2006/main"><dimension ref="A1:${lastCol}${lastRow}"/><sheetViews><sheetView workbookViewId="0"><pane ySplit="4" topLeftCell="A5" activePane="bottomLeft" state="frozen"/></sheetView></sheetViews><sheetFormatPr defaultRowHeight="17"/>${cols}<sheetData>${titleRow}${subtitle}${headings}${rows}</sheetData><autoFilter ref="A4:${lastCol}${Math.max(4,lastRow)}"/><mergeCells count="1"><mergeCell ref="A1:${lastCol}1"/></mergeCells></worksheet>`;
  }
  function stylesXml(){return XML_DECL+`<styleSheet xmlns="http://schemas.openxmlformats.org/spreadsheetml/2006/main"><numFmts count="1"><numFmt numFmtId="165" formatCode="0.0%"/></numFmts><fonts count="3"><font><sz val="11"/><name val="Aptos"/><color rgb="FF1E3447"/></font><font><b/><sz val="11"/><name val="Aptos"/><color rgb="FFFFFFFF"/></font><font><b/><sz val="15"/><name val="Aptos Display"/><color rgb="FF21432A"/></font></fonts><fills count="4"><fill><patternFill patternType="none"/></fill><fill><patternFill patternType="gray125"/></fill><fill><patternFill patternType="solid"><fgColor rgb="FF20394C"/><bgColor indexed="64"/></patternFill></fill><fill><patternFill patternType="solid"><fgColor rgb="FFE5F2D9"/><bgColor indexed="64"/></patternFill></fill></fills><borders count="2"><border><left/><right/><top/><bottom/><diagonal/></border><border><left/><right/><top/><bottom style="thin"><color rgb="FFD6E1E8"/></bottom><diagonal/></border></borders><cellStyleXfs count="1"><xf numFmtId="0" fontId="0" fillId="0" borderId="0"/></cellStyleXfs><cellXfs count="5"><xf numFmtId="0" fontId="0" fillId="0" borderId="0" xfId="0"/><xf numFmtId="0" fontId="1" fillId="2" borderId="1" xfId="0" applyFont="1" applyFill="1" applyBorder="1" applyAlignment="1"><alignment wrapText="1" vertical="center"/></xf><xf numFmtId="0" fontId="2" fillId="3" borderId="0" xfId="0" applyFont="1" applyFill="1" applyAlignment="1"><alignment vertical="center"/></xf><xf numFmtId="0" fontId="0" fillId="0" borderId="0" xfId="0" applyAlignment="1"><alignment vertical="center"/></xf><xf numFmtId="165" fontId="0" fillId="0" borderId="0" xfId="0" applyNumberFormat="1"/></cellXfs><cellStyles count="1"><cellStyle name="Normal" xfId="0" builtinId="0"/></cellStyles></styleSheet>`}
  function buildWorkbook(state) { return buildSheets(sheetsForJornada(state)); }
  function buildSheets(sheets) {
    const entries=[];
    const types=`${XML_DECL}<Types xmlns="http://schemas.openxmlformats.org/package/2006/content-types"><Default Extension="rels" ContentType="application/vnd.openxmlformats-package.relationships+xml"/><Default Extension="xml" ContentType="application/xml"/><Override PartName="/xl/workbook.xml" ContentType="application/vnd.openxmlformats-officedocument.spreadsheetml.sheet.main+xml"/><Override PartName="/xl/styles.xml" ContentType="application/vnd.openxmlformats-officedocument.spreadsheetml.styles+xml"/>${sheets.map((_,i)=>`<Override PartName="/xl/worksheets/sheet${i+1}.xml" ContentType="application/vnd.openxmlformats-officedocument.spreadsheetml.worksheet+xml"/>`).join('')}<Override PartName="/docProps/core.xml" ContentType="application/vnd.openxmlformats-package.core-properties+xml"/></Types>`;
    entries.push({path:'[Content_Types].xml',content:types});
    entries.push({path:'_rels/.rels',content:XML_DECL+`<Relationships xmlns="http://schemas.openxmlformats.org/package/2006/relationships"><Relationship Id="rId1" Type="http://schemas.openxmlformats.org/officeDocument/2006/relationships/officeDocument" Target="xl/workbook.xml"/><Relationship Id="rId2" Type="http://schemas.openxmlformats.org/package/2006/relationships/metadata/core-properties" Target="docProps/core.xml"/></Relationships>`});
    entries.push({path:'docProps/core.xml',content:XML_DECL+`<cp:coreProperties xmlns:cp="http://schemas.openxmlformats.org/package/2006/metadata/core-properties" xmlns:dc="http://purl.org/dc/elements/1.1/" xmlns:dcterms="http://purl.org/dc/terms/" xmlns:dcmitype="http://purl.org/dc/dcmitype/" xmlns:xsi="http://www.w3.org/2001/XMLSchema-instance"><dc:creator>Americano Open Play</dc:creator><cp:lastModifiedBy>Americano Open Play</cp:lastModifiedBy><dcterms:created xsi:type="dcterms:W3CDTF">${new Date().toISOString()}</dcterms:created></cp:coreProperties>`});
    entries.push({path:'xl/workbook.xml',content:XML_DECL+`<workbook xmlns="http://schemas.openxmlformats.org/spreadsheetml/2006/main" xmlns:r="http://schemas.openxmlformats.org/officeDocument/2006/relationships"><bookViews><workbookView activeTab="0"/></bookViews><sheets>${sheets.map((sheet,i)=>`<sheet name="${xml(sheet.title)}" sheetId="${i+1}" r:id="rId${i+1}"/>`).join('')}</sheets></workbook>`});
    entries.push({path:'xl/_rels/workbook.xml.rels',content:XML_DECL+`<Relationships xmlns="http://schemas.openxmlformats.org/package/2006/relationships">${sheets.map((_,i)=>`<Relationship Id="rId${i+1}" Type="http://schemas.openxmlformats.org/officeDocument/2006/relationships/worksheet" Target="worksheets/sheet${i+1}.xml"/>`).join('')}<Relationship Id="rId${sheets.length+1}" Type="http://schemas.openxmlformats.org/officeDocument/2006/relationships/styles" Target="styles.xml"/></Relationships>`});
    entries.push({path:'xl/styles.xml',content:stylesXml()});
    sheets.forEach((sheet,i)=>entries.push({path:`xl/worksheets/sheet${i+1}.xml`,content:sheetXml(sheet)}));
    return zip(entries);
  }
  function fileName(state){
    const d=state.sessionStartedAt?new Date(state.sessionStartedAt):new Date();
    const stamp=isNaN(d.getTime())?'Jornada':`${d.getFullYear()}-${String(d.getMonth()+1).padStart(2,'0')}-${String(d.getDate()).padStart(2,'0')}_${String(d.getHours()).padStart(2,'0')}${String(d.getMinutes()).padStart(2,'0')}`;
    return `Americano_Jornada_${stamp}.xlsx`;
  }
  function download(state){
    const bytes=buildWorkbook(state);
    const blob=new Blob([bytes],{type:'application/vnd.openxmlformats-officedocument.spreadsheetml.sheet'});
    const url=URL.createObjectURL(blob),a=document.createElement('a');
    a.href=url;a.download=fileName(state);document.body.appendChild(a);a.click();a.remove();
    setTimeout(()=>URL.revokeObjectURL(url),30000);
    return {fileName:fileName(state),size:bytes.byteLength};
  }
  global.AmericanoExcel={download,buildWorkbook,buildSheets,sheetsForJornada,fileName};
})(typeof window !== 'undefined' ? window : globalThis);
