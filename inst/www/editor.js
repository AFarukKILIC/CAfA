/* CAfA model editor: dependency-free SVG, keyboard and pointer controls. */
(function () {
  'use strict';
  const NS = 'http://www.w3.org/2000/svg';
  const emptyGraph = () => ({version:1,nodes:[],edges:[],moderations:[],covariances:[]});
  let graph = emptyGraph();
  let columns = [], mode = 'move', selected = null, source = null, undo = [], drag = null;
  let pendingAdd = null;
  let svg, palette, root, initialized = false, suppressClick = false;
  const $ = id => document.getElementById(id);
  const clone = v => JSON.parse(JSON.stringify(v));
  const key = e => e.from + '>' + e.to;
  const node = id => graph.nodes.find(n => n.id === id);
  function element(tag, attrs, text) {
    const el = document.createElementNS(NS,tag);
    Object.entries(attrs || {}).forEach(([k,v]) => el.setAttribute(k,v));
    if (text !== undefined) el.textContent = text;
    return el;
  }
  function remember() { undo.push(clone(graph)); if(undo.length>50) undo.shift(); }
  function send() {
    if(window.Shiny) Shiny.setInputValue('graph_state', JSON.stringify(graph), {priority:'event'});
    render();
  }
  function message(text) { $('editor-message').textContent = text; }
  function setMode(next) {
    mode=next; source=null;
    document.querySelectorAll('[data-tool]').forEach(b=>{b.classList.toggle('active',b.dataset.tool===mode); b.setAttribute('aria-pressed',b.dataset.tool===mode);});
    message(mode==='covariance'?'Kovaryans için iki X veya iki Y seçin.':mode==='path'?'Önce başlangıç, sonra hedef değişkeni tıklayın.':mode==='moderation'?'Önce W değişkenini, ardından düzenlenecek oku tıklayın.':mode==='delete'?'Silmek için bir değişkeni, oku veya kesikli düzenleyici çizgisini tıklayın.':'Değişkeni sürükleyin veya tıklayın; rolü pencereden seçin.');
    render();
  }
  function openRoleModal(variable) {
    const modal=$('role-modal'); if(!modal) return;
    $('role-modal-var').textContent=variable;
    modal.hidden=false;
    modal.classList.add('open');
    const first=modal.querySelector('.role-pick'); if(first) first.focus();
  }
  function closeRoleModal() {
    const modal=$('role-modal'); if(!modal) return;
    modal.hidden=true;
    modal.classList.remove('open');
    pendingAdd=null;
  }
  function addVariable(variable, point, role) {
    if(graph.nodes.some(n=>n.variable===variable)) return message('Bu değişken zaten tuvalde.');
    if(!role) {
      pendingAdd={variable, point: point || null};
      openRoleModal(variable);
      message('Rol seçin: Bağımsız (X), Bağımlı (Y), Aracı (M)…');
      return;
    }
    remember();
    const max=Math.max(0,...graph.nodes.map(n=>Number(n.id.slice(1))));
    const n={id:'n'+(max+1),variable,role,px:point?point.x:150+(graph.nodes.length%4)*195,py:point?point.y:160+Math.floor(graph.nodes.length/4)*110};
    graph.nodes.push(n); selected={type:'node',id:n.id};
    send();
    message(variable+' · '+role+' olarak eklendi.');
  }
  function confirmRole(role) {
    if(!pendingAdd) return;
    const job=pendingAdd;
    pendingAdd=null;
    const modal=$('role-modal');
    if(modal){ modal.hidden=true; modal.classList.remove('open'); }
    addVariable(job.variable, job.point, role);
  }
  function removeSelected() {
    if(!selected) return;
    remember();
    if(selected.type==='node') {
      const id=selected.id;
      graph.nodes=graph.nodes.filter(n=>n.id!==id);
      graph.edges=graph.edges.filter(e=>e.from!==id&&e.to!==id);
      graph.covariances=graph.covariances.filter(e=>e.from!==id&&e.to!==id);
      graph.moderations=graph.moderations.filter(e=>e.moderator!==id&&e.from!==id&&e.to!==id);
    } else if(selected.type==='edge') {
      graph.edges=graph.edges.filter(e=>key(e)!==selected.id);
      graph.moderations=graph.moderations.filter(e=>key(e)!==selected.id);
    } else if(selected.type==='covariance') {
      graph.covariances=graph.covariances.filter(e=>key(e)!==selected.id);
    } else graph.moderations=graph.moderations.filter(e=>key(e)!==selected.id);
    selected=null;source=null;send();
  }
  function position(event) {
    const p=svg.createSVGPoint(); p.x=event.clientX;p.y=event.clientY;
    const v=p.matrixTransform(svg.getScreenCTM().inverse());
    return {x:Math.max(80,Math.min(820,v.x)),y:Math.max(45,Math.min(485,v.y))};
  }
  function geometry(e) {
    const a=node(e.from),b=node(e.to); if(!a||!b) return null;
    const dx=b.px-a.px,dy=b.py-a.py;
    const scale=1/Math.max(Math.abs(dx)/76,Math.abs(dy)/29,1);
    const sx=a.px+dx*scale,sy=a.py+dy*scale,ex=b.px-dx*scale,ey=b.py-dy*scale;
    return {d:`M ${sx} ${sy} L ${ex} ${ey}`,x:(sx+ex)/2,y:(sy+ey)/2};
  }
  function clickNode(n) {
    selected={type:'node',id:n.id};
    if(mode==='delete') return removeSelected();
    if(mode==='path') {
      if(!source) {source=n.id;message('Hedef değişkeni tıklayın.');}
      else {
        if(source!==n.id&&!graph.edges.some(e=>e.from===source&&e.to===n.id)) {remember();graph.edges.push({from:source,to:n.id});}
        source=null;send();message('Yeni bir yol için başlangıç değişkenini tıklayın.');
      }
    } else if(mode==='covariance') {
      if(!['X','Y'].includes(n.role) || (source && node(source).role!==n.role)) {
        message('Kovaryans için iki X veya iki Y seçin.');
      } else if(!source) {
        source=n.id;
        message('Aynı roldeki ikinci değişkeni seçin.');
      } else if(source!==n.id) {
        const [from,to]=[source,n.id].sort();
        if(!graph.covariances.some(e=>[e.from,e.to].includes(from)&&[e.from,e.to].includes(to))) {
          remember();
          graph.covariances.push({from,to});
        }
        source=null;
        send();
        message('Kovaryans için iki X veya iki Y seçin.');
      }
    } else if(mode==='moderation') {
      if(n.role!=='W') {source=null;message('Düzenleyici olarak W rolündeki değişkeni seçin.');}
      else {source=n.id;message('Şimdi düzenlenecek okun üzerine tıklayın.');}
    }
    render();
  }
  function clickEdge(e) {
    selected={type:'edge',id:key(e)};
    if(mode==='delete') return removeSelected();
    if(mode==='moderation'&&source) {
      remember();graph.moderations=graph.moderations.filter(m=>key(m)!==key(e));
      graph.moderations.push({moderator:source,from:e.from,to:e.to});source=null;send();
      message('Düzenleyici bağlandı. Kesikli çizgi W’nin bu yol üzerindeki etkileşimini gösterir.');
    }
    render();
  }
  function renderPalette() {
    if(!palette) return;
    palette.replaceChildren();
    const filter=($('variable-search').value||'').toLocaleLowerCase('tr');
    const visible=columns.filter(c=>c.name.toLocaleLowerCase('tr').includes(filter));
    visible.forEach(c=>{
      const used=graph.nodes.some(n=>n.variable===c.name);
      const btn=document.createElement('button');btn.type='button';btn.className='variable-chip';
      btn.draggable=!!(c.numeric&&!used);btn.classList.toggle('used',used);btn.disabled=!c.numeric;
      const span=document.createElement('span');span.textContent=c.name;btn.append(span);
      const badges=document.createElement('span');badges.className='chip-badges';
      const type=document.createElement('small');type.className=c.numeric?'badge-num':'badge-cat';type.textContent=used?'✓':(c.numeric?'sayısal':'metin');badges.append(type);
      if(c.numeric && Number(c.missing)>0){const miss=document.createElement('small');miss.className='badge-miss';miss.textContent='eksik '+c.missing;badges.append(miss);}
      btn.append(badges);
      btn.title=used?'Tuvalde':(c.numeric?'Sürükleyin veya tıklayın; rolü seçin.':'Bu sürüm sayısal değişken gerektirir.');
      btn.setAttribute('role','listitem');
      btn.onclick=()=>{ if(used||!c.numeric) return; addVariable(c.name); };
      btn.ondragstart=e=>{
        if(!c.numeric||used){e.preventDefault();return;}
        e.dataTransfer.setData('text/plain',c.name);
        e.dataTransfer.effectAllowed='copy';
        btn.classList.add('dragging');
      };
      btn.ondragend=()=>btn.classList.remove('dragging');
      palette.append(btn);
    });
    if(!columns.length) {
      const p=document.createElement('p');p.className='palette-empty';p.textContent='Önce veri yükleyin veya örnek veriyle başlayın.';palette.append(p);
    } else if(!visible.length) {
      const p=document.createElement('p');p.className='palette-empty';p.textContent='Aramayla eşleşen değişken yok.';palette.append(p);
    }
  }
  function renderSelection() {
    const n=selected&&selected.type==='node'?node(selected.id):null;
    $('selection-label').textContent=n?(n.variable+' · '+n.role):selected?.type==='covariance'?'Seçili kovaryans':selected?'Seçili yol':'Değişken seçilmedi';
    $('editor-remove').disabled=!selected;
    $('editor-undo').disabled=!undo.length;
    $('editor-count').textContent=graph.nodes.length+' değişken · '+graph.edges.length+' yol · '+graph.moderations.length+' etkileşim';
    $('editor-empty').hidden=!!graph.nodes.length;
  }
  function render() {
    if(!svg) return;
    const content=$('graph-content');content.replaceChildren();
    function drawEdge(e, covariance=false) {
      const geo=geometry(e);if(!geo) return;
      const type=covariance?'covariance':'edge';
      const group=element('g',{'class':'edge-group'+(selected?.type===type&&selected.id===key(e)?' selected':'')});
      const attrs={d:geo.d,'class':'edge-line','marker-end':'url(#cafa-arrow)'};
      if(covariance) Object.assign(attrs,{'marker-start':'url(#cafa-arrow)','stroke-dasharray':'3 4'});
      group.append(element('path',attrs));
      const hit=element('path',{d:geo.d,'class':'edge-hit',tabindex:0,role:'button','aria-label':node(e.from).variable+(covariance?' ↔ ':' → ')+node(e.to).variable});
      const select=()=>{
        if(!covariance) return clickEdge(e);
        selected={type,id:key(e)};
        if(mode==='delete') removeSelected(); else render();
      };
      hit.onclick=ev=>{ev.stopPropagation();select();};
      hit.onkeydown=ev=>{if(ev.key==='Enter'||ev.key===' '){ev.preventDefault();select();}};
      group.append(hit);content.append(group);
    }
    graph.edges.forEach(e=>drawEdge(e));
    graph.moderations.forEach(e=>{
      const geo=geometry(e),w=node(e.moderator);if(!geo||!w) return;
      const line=element('path',{d:`M ${w.px} ${w.py+29} L ${geo.x} ${geo.y}`,'class':'mod-line','marker-end':'url(#cafa-mod-arrow)',tabindex:0,role:'button','aria-label':'Düzenleyici bağlantısı: '+w.variable});
      line.onclick=ev=>{ev.stopPropagation();selected={type:'mod',id:key(e)};if(mode==='delete') removeSelected();else renderSelection();};content.append(line);
    });
    graph.covariances.forEach(e=>drawEdge(e,true));
    graph.nodes.forEach(n=>{
      const group=element('g',{transform:`translate(${n.px},${n.py})`,'class':'node'+((selected&&selected.type==='node'&&selected.id===n.id)||source===n.id?' selected':''),'data-role':n.role,'data-node-id':n.id,tabindex:0,role:'button','aria-label':n.role+': '+n.variable});
      group.append(element('title',{},n.variable+' · '+n.role));
      group.append(element('rect',{x:-76,y:-29,width:152,height:58}));
      group.append(element('text',{x:0,y:-8,'text-anchor':'middle','class':'role-label'},{X:'BAĞIMSIZ · X',Y:'BAĞIMLI · Y',M:'ARACI · M',W:'DÜZENLEYİCİ · W',C:'KOVARYAT'}[n.role]));
      group.append(element('text',{x:0,y:12,'text-anchor':'middle'},n.variable.length>18?n.variable.slice(0,17)+'…':n.variable));
      group.onpointerdown=ev=>{
        if(mode!=='move'||ev.button!==0) return;
        const p=position(ev);drag={id:n.id,start:p,ox:n.px,oy:n.py,moved:false};
        svg.setPointerCapture(ev.pointerId);ev.preventDefault();
        selected={type:"node",id:n.id};
      };
      group.onclick=ev=>{ev.stopPropagation();if(suppressClick||(drag&&drag.moved)) return;clickNode(n);};
      group.onkeydown=ev=>{if(mode==='move' && ['ArrowLeft','ArrowRight','ArrowUp','ArrowDown'].includes(ev.key)){ev.preventDefault();remember();n.px=Math.max(80,Math.min(820,n.px+(ev.key==='ArrowLeft'?-10:ev.key==='ArrowRight'?10:0)));n.py=Math.max(45,Math.min(485,n.py+(ev.key==='ArrowUp'?-10:ev.key==='ArrowDown'?10:0)));send();return;}if(ev.key==='Enter'||ev.key===' '){ev.preventDefault();clickNode(n);}};
      content.append(group);
    });
    renderPalette();renderSelection();
  }
  function download(name,type,content) {
    const url=URL.createObjectURL(new Blob([content],{type}));
    const a=document.createElement('a');a.href=url;a.download=name;a.click();setTimeout(()=>URL.revokeObjectURL(url),1000);
  }
  function init() {
    if(initialized||!$('model-svg')||!window.Shiny||!Shiny.setInputValue) return;
    initialized=true;svg=$('model-svg');palette=$('variable-palette');root=$('model-editor');
    document.querySelectorAll('[data-tool]').forEach(b=>b.onclick=()=>setMode(b.dataset.tool));
    document.addEventListener('click',e=>{
      const b=e.target.closest('[data-page]');
      if(!b||b.closest('#language-gate')) return;
      Shiny.setInputValue('navigate',b.dataset.page,{priority:'event'});
      document.querySelectorAll('.cafa-nav [data-page],.workflow-strip [data-page]').forEach(n=>n.classList.toggle('active',n.dataset.page===b.dataset.page));
    });
    $('variable-search').oninput=renderPalette;
    $('editor-remove').onclick=removeSelected;
    $('editor-undo').onclick=()=>{if(undo.length){graph=undo.pop();selected=null;source=null;send();}};
    $('editor-clear').onclick=()=>{if(!graph.nodes.length)return;remember();graph=emptyGraph();selected=null;source=null;send();};
    $('editor-save').onclick=()=>download('CAfA-model.json','application/json',JSON.stringify(graph,null,2));
    $('editor-svg').onclick=()=>{
      const copy=svg.cloneNode(true);copy.setAttribute('xmlns',NS);copy.style.background='white';
      const style=element('style',{},'.edge-line{fill:none;stroke:#64748b;stroke-width:2}.edge-hit{display:none}.mod-line{fill:none;stroke:#8b5cf6;stroke-width:2;stroke-dasharray:6 4}.node rect{fill:white;stroke:#94a3b8;stroke-width:1.5;rx:10}.node text{font:600 13px Arial;fill:#1e293b}.node .role-label{font:9px Arial;fill:#64748b}.node[data-role="M"] rect{fill:#eff6ff;stroke:#93c5fd}.node[data-role="W"] rect{fill:#faf5ff;stroke:#c4b5fd}');copy.prepend(style);
      download('CAfA-model.svg','image/svg+xml',new XMLSerializer().serializeToString(copy));
    };
    document.querySelectorAll('#role-modal .role-pick').forEach(b=>b.onclick=()=>confirmRole(b.dataset.role));
    const cancel=$('role-modal-cancel'); if(cancel) cancel.onclick=()=>{closeRoleModal();message('Ekleme iptal edildi.');};
    const modal=$('role-modal');
    if(modal){
      modal.addEventListener('click',e=>{if(e.target===modal){closeRoleModal();message('Ekleme iptal edildi.');}});
      document.addEventListener('keydown',e=>{
        if(e.key==='Escape' && modal.classList.contains('open')){closeRoleModal();message('Ekleme iptal edildi.');}
      });
    }
    svg.ondragover=e=>{e.preventDefault();e.dataTransfer.dropEffect='copy';svg.classList.add('drop-target');};
    svg.ondragleave=()=>svg.classList.remove('drop-target');
    svg.ondrop=e=>{
      e.preventDefault();svg.classList.remove('drop-target');
      const v=e.dataTransfer.getData('text/plain');
      if(columns.some(c=>c.name===v&&c.numeric)) addVariable(v,position(e));
    };
    svg.onpointermove=e=>{
      if(!drag) return;const p=position(e);
      if(!drag.moved && Math.hypot(p.x-drag.start.x,p.y-drag.start.y)>4){remember();drag.moved=true;}
      if(drag.moved){const n=node(drag.id);n.px=Math.max(80,Math.min(820,drag.ox+p.x-drag.start.x));n.py=Math.max(45,Math.min(485,drag.oy+p.y-drag.start.y));
        // Preserve the pointer target while dragging.
        const group=Array.from($("graph-content").children).find(el=>el.getAttribute("data-node-id")===n.id);
        if(group) group.setAttribute("transform",`translate(${n.px},${n.py})`);
        graph.edges.forEach((e,i)=>{const geo=geometry(e);if(geo) Array.from($("graph-content").children[i].children).forEach(el=>el.setAttribute("d",geo.d));});
        graph.moderations.forEach((e,i)=>{const geo=geometry(e),w=node(e.moderator);if(geo&&w) $("graph-content").children[graph.edges.length+i].setAttribute("d",`M ${w.px} ${w.py+29} L ${geo.x} ${geo.y}`);});
        graph.covariances.forEach((e,i)=>{
          const geo=geometry(e), group=$('graph-content').children[graph.edges.length+graph.moderations.length+i];
          if(geo&&group) for(const path of group.children) path.setAttribute('d',geo.d);
        });
      }
    };
    svg.onpointerup=()=>{
      if(!drag) return;
      const ended=drag;drag=null;suppressClick=true;
      if(ended.moved) send();else clickNode(node(ended.id));
      setTimeout(()=>{suppressClick=false;},0);
    };
    svg.onpointercancel=()=>{if(drag&&drag.moved)send();drag=null;};
    svg.onclick=e=>{if(suppressClick)return;if(e.target===svg||e.target.id==='graph-content'){selected=null;source=null;render();}};
    root.onkeydown=e=>{
      if($('role-modal')&&$('role-modal').classList.contains('open')) return;
      if(e.target.closest('input,select,textarea,button'))return;
      if(e.key==='Delete'||e.key==='Backspace'){e.preventDefault();removeSelected();}
      if(e.key==='Escape'){selected=null;source=null;setMode('move');}
    };
    Shiny.addCustomMessageHandler('cafa-columns',msg=>{columns=msg.columns||[];renderPalette();});
    Shiny.addCustomMessageHandler('cafa-graph',msg=>{graph={...emptyGraph(),...clone(msg.graph)};graph.covariances=graph.covariances||[];undo=[];selected=null;source=null;send();});
    Shiny.addCustomMessageHandler('cafa-page',msg=>document.querySelectorAll('[data-page]').forEach(b=>b.classList.toggle('active',b.dataset.page===msg.page)));
    let runEnabled=false;
    const runLabel={tr:'Analizi çalıştır',en:'Run analysis'};
    const runBusy={tr:'Hesaplanıyor...',en:'Computing...'};
    const setRunBusy=busy=>{
      const b=document.getElementById('run');
      if(!b) return;
      const lang=(document.documentElement.lang||'tr').toLowerCase().startsWith('en')?'en':'tr';
      if(busy){
        if(!b.dataset.idleLabel) b.dataset.idleLabel=b.textContent.trim()||runLabel[lang];
        b.classList.add('is-busy');
        b.disabled=true;
        b.setAttribute('aria-disabled','true');
        b.innerHTML='<span class="run-spinner" aria-hidden="true"></span>'+(runBusy[lang]||runBusy.tr);
      } else {
        b.classList.remove('is-busy');
        b.textContent=b.dataset.idleLabel||runLabel[lang]||runLabel.tr;
        b.disabled=!runEnabled;
        b.classList.toggle('is-disabled',!runEnabled);
        b.setAttribute('aria-disabled',String(!runEnabled));
      }
    };
    const setAnalyzing=busy=>{
      document.body.classList.toggle('cafa-analyzing',!!busy);
      setRunBusy(!!busy);
      document.querySelectorAll('.cafa-busy-overlay').forEach(el=>el.setAttribute('aria-hidden', busy ? 'false' : 'true'));
    };
    Shiny.addCustomMessageHandler('cafa-run-enabled',msg=>{
      runEnabled=!!msg.enabled;
      ['run','diagnose'].forEach(id=>{
        const b=document.getElementById(id);
        if(!b) return;
        if(id==='run' && b.classList.contains('is-busy')) return;
        b.disabled=!runEnabled;
        b.classList.toggle('is-disabled',!runEnabled);
        b.setAttribute('aria-disabled',String(!runEnabled));
      });
      const hint=document.getElementById('run-disabled-hint');
      if(hint){if(runEnabled) hint.setAttribute('hidden','hidden'); else hint.removeAttribute('hidden');}
    });
    Shiny.addCustomMessageHandler('cafa-analysis-busy',msg=>setAnalyzing(!!msg.busy));
    document.addEventListener('click',e=>{
      const run=e.target.closest('#run, #rerun_stale, #rerun_stale_summary');
      if(!run||run.disabled||run.classList.contains('is-busy')) return;
      setAnalyzing(true);
    });
    setMode('move');send();Shiny.setInputValue('graph_ready',Date.now(),{priority:'event'});
  }
  document.addEventListener('DOMContentLoaded',init);
  if(window.jQuery) window.jQuery(document).on('shiny:connected',init);
  else document.addEventListener('shiny:connected',init);
})();
