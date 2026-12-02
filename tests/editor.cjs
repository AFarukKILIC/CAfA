// Model-editor interaction regression tests, without a browser dependency.
const fs = require('node:fs');
const vm = require('node:vm');
const assert = require('node:assert/strict');
class Element {
  constructor(tag='div') { this.tagName=tag;this.children=[];this.attrs={};this.value='';this.classList={toggle(){},add(){},remove(){}}; }
  setAttribute(k,v){this.attrs[k]=v;}
  getAttribute(k){return this.attrs[k];}
  append(...els){this.children.push(...els);}
  replaceChildren(...els){this.children=els;}
  prepend(el){this.children.unshift(el);}
  closest(){return null;}
  querySelector(){return null;}
  addEventListener(){}
  getScreenCTM(){return {inverse(){return {};}};}
  createSVGPoint(){return {x:0,y:0,matrixTransform(){return {x:this.x,y:this.y};}};}
  setPointerCapture(){}
}
const ids = ['model-svg','graph-content','variable-palette','model-editor','editor-message','role-modal','role-modal-var','variable-search','selection-label','editor-remove','editor-undo','editor-empty','editor-count','editor-clear','editor-save','editor-svg','run'];
const elements = Object.fromEntries(ids.map(id=>[id,new Element()]));
const tools = ['move','path','moderation','covariance','delete'].map(tool=>Object.assign(new Element('button'),{dataset:{tool}}));
const roles = ['X','M','Y','W','C'].map(role=>Object.assign(new Element('button'),{dataset:{role}}));
const handlers = {};let last, sends=0;
const shiny = {setInputValue(name,value){if(name==='graph_state'){last=JSON.parse(value);sends++;}},addCustomMessageHandler(name,handler){handlers[name]=handler;}};
let init;
const document = {
  body:new Element(),
  getElementById:id=>elements[id],createElementNS:(_,tag)=>new Element(tag),createElement:tag=>new Element(tag),
  querySelectorAll:q=>q==='[data-tool]'?tools:q==='#role-modal .role-pick'?roles:[],
  addEventListener:(event,handler)=>{if(event==='DOMContentLoaded')init=handler;}
};
const context={document,window:{Shiny:shiny},Shiny:shiny,console,setTimeout,Blob,URL,Date};
vm.runInNewContext(fs.readFileSync('inst/www/editor.js','utf8'),context);init();
handlers['cafa-columns']({columns:['X','M','Y','W','Z'].map(name=>({name,numeric:true}))});
handlers['cafa-graph']({graph:{version:1,nodes:[
  {id:'n1',variable:'X',role:'X',px:120,py:310},
  {id:'n2',variable:'M',role:'M',px:450,py:220},
  {id:'n3',variable:'Y',role:'Y',px:780,py:310}],
  edges:[{from:'n1',to:'n3'},{from:'n1',to:'n2'},{from:'n2',to:'n3'}],moderations:[]}});
assert.equal(sends,0,'Server graph updates must not echo a graph_state input');
const click = {stopPropagation(){},preventDefault(){}};
const findNode=id=>elements['graph-content'].children.find(e=>e.attrs['data-node-id']===id);
const findEdge=label=>elements['graph-content'].children.flatMap(e=>e.children).find(e=>e.attrs['aria-label']===label);
const tool=name=>tools.find(t=>t.dataset.tool===name).onclick();
tool('delete');findEdge('X → M').onclick(click);assert.equal(last.edges.length,2);
tool('path');findNode('n1').onclick(click);findNode('n2').onclick(click);assert.equal(last.edges.length,3);
elements['variable-palette'].children[3].onclick();
assert.equal(elements['role-modal'].hidden,false);
roles.find(r=>r.dataset.role==='W').onclick();
assert.equal(last.nodes[3].role,'W');
tool('moderation');findNode('n4').onclick(click);findEdge('X → M').onclick(click);
assert.equal(last.moderations.length,1);assert.equal(last.moderations[0].moderator,'n4');
tool('move');findNode('n1').onpointerdown({...click,clientX:120,clientY:310,button:0,pointerId:1});
const originalNode=findNode('n1');
elements['model-svg'].onpointermove({clientX:180,clientY:330});
assert.equal(findNode('n1'),originalNode,'Drag must preserve node DOM');
elements['model-svg'].onpointerup();
assert.equal(last.nodes[0].px,180);assert.equal(last.nodes[0].py,330);
findNode('n1').onkeydown({...click,key:'ArrowRight'});
assert.equal(last.nodes[0].px,190);
elements['editor-undo'].onclick();assert.equal(last.nodes[0].px,180);
// A click must select the node even though the SVG captures the pointer.
findNode('n4').onpointerdown({...click,clientX:735,clientY:160,button:0,pointerId:1});
elements['model-svg'].onpointerup();
assert.equal(elements['selection-label'].textContent,'W · W');
elements['editor-remove'].onclick();assert.equal(last.nodes.length,3);assert.equal(last.moderations.length,0);
elements['editor-undo'].onclick();assert.equal(last.nodes.length,4);assert.equal(last.moderations.length,1);
elements['editor-clear'].onclick();assert.equal(last.nodes.length,0);
elements['editor-undo'].onclick();assert.equal(last.nodes.length,4);
elements['variable-palette'].children[4].onclick();
roles.find(r=>r.dataset.role==='X').onclick();
tool('covariance');
findNode('n1').onkeydown({...click,key:'Enter'});
findNode('n5').onkeydown({...click,key:'Enter'});
assert.equal(last.covariances.length,1);
tool('delete');findEdge('X ↔ Z').onclick(click);
assert.equal(last.covariances.length,0);
const graphWithMissingEdge=JSON.parse(JSON.stringify(last));
graphWithMissingEdge.edges.unshift({from:'n1',to:'missing'});
const sendsBeforeRestore=sends;
handlers['cafa-graph']({graph:graphWithMissingEdge});
assert.equal(sends,sendsBeforeRestore);
tool('move');
const before=findEdge('X → M').getAttribute('d');
findNode('n1').onpointerdown({...click,clientX:180,clientY:330,button:0,pointerId:2});
elements['model-svg'].onpointermove({clientX:230,clientY:340});
assert.notEqual(findEdge('X → M').getAttribute('d'),before);
elements['model-svg'].onpointerup();

elements.run.textContent='Run analysis';
handlers['cafa-analysis-busy']({busy:true});
assert.match(elements.run.innerHTML,/Hesaplanıyor/);
handlers['cafa-analysis-busy']({busy:false});
assert.equal(elements.run.textContent,'Analizi çalıştır','Idle label must remain translatable after a language change');
console.log('PASS role assignment, paths, moderation, covariance, drag, delete, undo and clear');
