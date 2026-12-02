'use strict';
const {app,BrowserWindow,Menu,shell,dialog}=require('electron');
const {spawn,spawnSync}=require('node:child_process');
const fs=require('node:fs'),path=require('node:path'),net=require('node:net'),http=require('node:http');
let window,worker,origin,closing=false;
const argument=name=>process.argv.find(a=>a.startsWith(`--${name}=`))?.slice(name.length+3);
const bundled=app.isPackaged;
const library=bundled?path.join(process.resourcesPath,'library'):argument('library');
const root=bundled?path.join(library,'CAfA'):argument('source');
const rscript=bundled?path.join(process.resourcesPath,'runtime','R','bin','x64','Rscript.exe'):argument('rscript');
app.setName('CAfA');
app.setAppUserModelId('edu.trakya.cafa');
function log(message){const folder=path.join(app.getPath('userData'),'logs');fs.mkdirSync(folder,{recursive:true});fs.appendFileSync(path.join(folder,'startup.log'),`${new Date().toISOString()} ${message}\n`);}
function external(url){try{const p=new URL(url);if(p.protocol==='https:'&&['lavaan.ugent.be','www.lavaan.ugent.be','www.researchgate.net','researchgate.net'].includes(p.hostname))shell.openExternal(url);else if(p.protocol==='mailto:'&&['afarukkilic@trakya.edu.tr','abdullahfarukkilic@gmail.com','alperenyandi@gmail.com'].includes(p.pathname))shell.openExternal(url);}catch{}}
function port(){return new Promise((resolve,reject)=>{const s=net.createServer();s.once('error',reject);s.listen(0,'127.0.0.1',()=>{const n=s.address().port;s.close(e=>e?reject(e):resolve(n));});});}
function ready(url){const deadline=Date.now()+180000;return new Promise((resolve,reject)=>{function poll(){
  if(closing)return reject(new Error('Application closed.'));
  if(!worker?.pid||worker.exitCode!==null)return reject(new Error('R stopped during startup. See the startup log.'));
  if(Date.now()>deadline)return reject(new Error('R startup timed out. See the startup log.'));
  const request=http.get(`${url}__cafa_health__`,r=>{r.resume();if(r.statusCode<500)resolve();else setTimeout(poll,350);});
  request.setTimeout(1500,()=>request.destroy());request.on('error',()=>setTimeout(poll,350));
}poll();});}
async function start(){
  if(!root||!rscript||!fs.existsSync(root)||!fs.existsSync(rscript)){
    throw new Error(bundled?'CAfA files are missing. Reinstall CAfA using the setup program.':'Start CAfA with run_app() or CAfA.vbs.');
  }
  Menu.setApplicationMenu(null);
  const logo=path.join(root,fs.existsSync(path.join(root,'inst','www'))?'inst/www':'www','cafa-icon-3d.png');
  window=new BrowserWindow({title:'CAfA',icon:fs.existsSync(logo)?logo:undefined,width:1440,height:920,minWidth:1000,minHeight:700,backgroundColor:'#f1f5f9',show:false,webPreferences:{nodeIntegration:false,contextIsolation:true,sandbox:true,webSecurity:true}});
  window.once('ready-to-show',()=>{window.maximize();window.show();});
  window.webContents.setWindowOpenHandler(({url})=>{external(url);return {action:'deny'};});
  window.webContents.on('will-navigate',(event,url)=>{if(origin&&new URL(url).origin===origin)return;event.preventDefault();external(url);});
  window.webContents.session.on('will-download',(_event,item)=>item.setSaveDialogOptions({defaultPath:path.join(app.getPath('downloads'),item.getFilename())}));
  await window.loadFile(path.join(__dirname,'loading.html'));
  const n=await port();origin=`http://127.0.0.1:${n}`;
  const env={...process.env,LC_ALL:'English_United States.utf8'};
  const launchScript=path.join(bundled?process.resourcesPath:__dirname,'launch.R');
  const args=['--vanilla',launchScript,`--source=${root}`,`--port=${n}`,`--library=${library||''}`];
  if(bundled){
    for(const key of Object.keys(env)){
      if(['R_HOME','R_ARCH','R_LIBS','R_LIBS_USER','R_LIBS_SITE'].includes(key.toUpperCase()))delete env[key];
    }
    env.R_LIBS=library;
    env.R_LIBS_USER=library;
    env.R_LIBS_SITE='';
    args.push('--bundled');
  }
  worker=spawn(rscript,args,{cwd:root,windowsHide:true,stdio:['ignore','pipe','pipe'],env});
  worker.stdout.on('data',data=>log(data.toString()));worker.stderr.on('data',data=>log(data.toString()));worker.on('error',error=>log(error.stack));
  worker.on('exit',code=>{log(`R exited: ${code}`);if(!closing&&window&&!window.isDestroyed())dialog.showErrorBox('CAfA',`R stopped (code ${code}). See ${path.join(app.getPath('userData'),'logs','startup.log')}`);});
  await ready(`${origin}/`);if(!closing)await window.loadURL(`${origin}/`);
}
if(!app.requestSingleInstanceLock())app.quit();else{app.on('second-instance',()=>{if(window){if(window.isMinimized())window.restore();window.focus();}});app.whenReady().then(start).catch(error=>{log(error.stack);dialog.showErrorBox('CAfA',error.message);app.quit();});}
app.on('before-quit',()=>{
  closing=true;
  if(!worker?.pid||worker.exitCode!==null||worker.signalCode!==null)return;
  if(process.platform==='win32'){
    const taskkill=path.join(process.env.SystemRoot||'C:\\Windows','System32','taskkill.exe');
    const killed=spawnSync(taskkill,['/PID',String(worker.pid),'/T','/F'],{windowsHide:true,stdio:'ignore',timeout:5000});
    if(killed.status===0)return;
  }
  worker.kill();
});
app.on('window-all-closed',()=>app.quit());
