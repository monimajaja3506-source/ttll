// iPad 版主程式：安裝檔案 → 啟動 R（webR）→ 開啟統計所畫面。資料全部留在這台裝置上。
const C='ttll-files', BASE=new URL('./',location).pathname, T0=performance.now();
const $=s=>document.querySelector(s), T=window.TTLL={log:[],out:[]};
const say=(s,p)=>{ $('#msg').textContent=s; if(p!=null) $('#bar i').style.width=(100*p)+'%'; T.log.push([((performance.now()-T0)/1000).toFixed(1),s]) };
const ask=(s,bs)=>new Promise(r=>{ say(s); $('#btns').replaceChildren(...bs.map(([t,v,alt])=>{const b=document.createElement('button'); b.textContent=t; if(alt)b.className='alt'; b.onclick=()=>{$('#btns').replaceChildren(); r(v)}; return b})) });
const MB=n=>Math.max(1,Math.round(n/1e6))+' MB';
// ---- 這台裝置上的小儲存區（暫存的工作、API 設定） ----
const idb=new Promise((ok,no)=>{const q=indexedDB.open('ttll',1); q.onupgradeneeded=()=>q.result.createObjectStore('kv'); q.onsuccess=()=>ok(q.result); q.onerror=()=>no(q.error)});
const kv=T.kv={ async op(mode,f){const s=(await idb).transaction('kv',mode).objectStore('kv'), q=f(s); return new Promise((ok,no)=>{q.onsuccess=()=>ok(q.result); q.onerror=()=>no(q.error)})},
  get:k=>kv.op('readonly',s=>s.get(k)), set:(k,v)=>kv.op('readwrite',s=>s.put(v,k)), del:k=>kv.op('readwrite',s=>s.delete(k)) };

async function isolate(){
  if(!('serviceWorker' in navigator)||!('caches' in window)) throw Error('這個瀏覽器不支援離線執行。請用 https 網址，並以 Safari 開啟（不要用私密瀏覽）。');
  await navigator.serviceWorker.register('sw.js',{updateViaCache:'none'}); await navigator.serviceWorker.ready;
  if(!navigator.serviceWorker.controller) await Promise.race([new Promise(r=>navigator.serviceWorker.addEventListener('controllerchange',r,{once:true})),new Promise(r=>setTimeout(r,4000))]);
  if(!window.crossOriginIsolated){ const n=+(sessionStorage.iso||0); if(n<3){ sessionStorage.iso=n+1; location.reload(); return new Promise(()=>{}) } throw Error('無法啟用瀏覽器的隔離模式。請關閉所有分頁後重新開啟，或更新 iPadOS。') }
  sessionStorage.removeItem('iso');
}
async function install(){
  const c=await caches.open(C), mk=BASE+'__manifest', old=await c.match(mk).then(r=>r&&r.json());
  let neu=null; try{ const a=new AbortController(), t=setTimeout(()=>a.abort(),old?3500:20000); const r=await fetch('files.json?net=1',{cache:'no-store',signal:a.signal}); clearTimeout(t); if(r.ok) neu=await r.json() }catch(e){}
  if(!neu){ if(old) return old; throw Error('第一次使用需要網路，才能下載程式。請連上網路後重新開啟。') }
  if(old&&old.version===neu.version) return old;
  const have=new Set((await c.keys()).map(r=>new URL(r.url).pathname.split('/__h/')[1]));
  const need=[...new Map(neu.files.filter(f=>!have.has(f.h)).map(f=>[f.h,f])).values()], tot=need.reduce((s,f)=>s+f.d,0);
  if(old&&!T.auto&&!(await ask(`有新版本（下載約 ${MB(tot)}）。`,[['更新',true],['先用原本的版本',false,true]]))) return old;
  if(!old&&!T.auto&&tot>5e6) await ask(`第一次使用要下載程式（約 ${MB(tot)}），建議使用 Wi-Fi。\n下載後不需要網路也能分析，資料不會離開這台 iPad。`,[['下載並安裝',true]]);
  try{ await navigator.storage?.persist?.() }catch(e){}
  let got=0; const q=need.slice().sort((a,b)=>b.d-a.d), fail=[];
  const one=async f=>{ for(let k=0;;k++) try{
      const r=await fetch(f.p.split('/').map(encodeURIComponent).join('/')+(f.z?'.gz':'')+'?net='+f.h.slice(0,8),{cache:'no-store'}); if(!r.ok) throw Error(r.status);
      let b=await r.blob(); if(f.z) b=await new Response(b.stream().pipeThrough(new DecompressionStream('gzip'))).blob();
      if(b.size!==f.n) throw Error('大小不符'); 
      const h=[...new Uint8Array(await crypto.subtle.digest('SHA-256',await b.arrayBuffer()))].map(x=>x.toString(16).padStart(2,'0')).join('').slice(0,32); if(h!==f.h) throw Error('內容不符');
      await c.put(BASE+'__h/'+f.h,new Response(b)); got+=f.d; say(`下載程式… ${MB(got)}／${MB(tot)}`,got/tot); return
    }catch(e){ if(e.name==='QuotaExceededError') throw Error('iPad 的儲存空間不足，請清出約 500 MB 後再試。'); if(k>=3) throw Error(`下載失敗（${f.p}：${e.message}）。請檢查網路後重新開啟，已下載的部分不必重來。`); await new Promise(r=>setTimeout(r,1500*(k+1))) } };
  await Promise.all([0,1,2,3].map(async()=>{ while(q.length) await one(q.shift()) }));
  await c.put(mk,new Response(JSON.stringify(neu))); navigator.serviceWorker.controller?.postMessage('manifest');
  const keep=new Set(neu.files.map(f=>f.h)); for(const r of await c.keys()){ const h=new URL(r.url).pathname.split('/__h/')[1]; if(h&&!keep.has(h)) await c.delete(r) }
  if(old){ location.reload(); return new Promise(()=>{}) }
  return neu;
}
async function boot(){
  say('準備中…',0); await isolate(); const man=await install(); T.version=man.version;
  say('啟動 R…',.15); const c=await caches.open(C), blob=async p=>{const r=await c.match(BASE+'__h/'+man.files.find(f=>f.p===p).h); if(!r) throw Error('缺少檔案 '+p); return r.blob()};
  const { WebR }=await import('./webr/webr.mjs');
  const w=T.webR=new WebR({baseUrl:new URL('webr/',location).href}); await w.init();
  const wait=new Map(), socks=new Map(); let n=0, hn=0; T.busy=0;
  (async()=>{for(;;){const m=await w.read();
    if(m.type==='_webR_httpuv_TcpResponse'){const f=wait.get(m.uuid); wait.delete(m.uuid); f&&f(m.data)}
    else if(m.type==='_webR_httpuv_WSResponse'){const d=m.data,s=socks.get(d.handle); if(s){ if(d.type==='websocket.send') s.recv(d.binary?new Uint8Array(d.message).buffer:d.message); else s.closed()} }
    else if(m.type==='stdout'||m.type==='stderr'){ T.out.push(m.data); if(T.out.length>400) T.out.splice(0,200) } }})();
  // 把畫面的請求交給 R 裡的 Shiny
  T.http=async r=>{ const id='r'+(++n), toA=x=>x&&x.values?x.values:[x];
    const env={REQUEST_METHOD:r.method||'GET',PATH_INFO:decodeURIComponent(r.path),SCRIPT_NAME:'',QUERY_STRING:r.query||'',SERVER_NAME:'127.0.0.1',SERVER_PORT:'80',HTTP_HOST:'127.0.0.1','rook.url_scheme':'http','rook.version':'1.1-0',UUID:id};
    for(const[k,v]of r.headers||[]){ env['HTTP_'+k.toUpperCase().replace(/-/g,'_')]=v; if(k==='content-type')env.CONTENT_TYPE=v }
    if(r.body){env.CONTENT_LENGTH=String(r.body.length); await w.FS.writeFile('/tmp/'+id,r.body)}
    const p=new Promise(f=>wait.set(id,f));
    await w.evalRVoid(`.ipad_request(jsonlite::fromJSON(j), ${r.body?`'/tmp/${id}'`:'NULL'})`,{env:{j:JSON.stringify(env)}});
    const d=await p, h=[], H=d.headers;
    if(H&&H.names) H.names.forEach((k,i)=>h.push([k,String(toA(H.values[i])[0])])); else for(const k in H||{}) h.push([k,String(toA(H[k])[0])]);
    let b=d.body; if(b&&b.values) b=b.values; if(Array.isArray(b)) b=typeof b[0]==='number'?new Uint8Array(b):b.join('');
    if(r.path==='/'){ if(typeof b!=='string') b=new TextDecoder().decode(b); b=b.replace('<head>',`<head><link rel="stylesheet" href="${BASE}ipad.css"><script src="${BASE}ipad.js"><\/script>`) }
    return {status:toA(d.status)[0],headers:h.filter(([k])=>k.toLowerCase()!=='content-length'),body:b} };
  navigator.serviceWorker.addEventListener('message',async e=>{ if(e.data?.type!=='http')return; let r; try{r=await T.http(e.data)}catch(x){T.out.push('HTTP '+e.data.path+' '+x); r={status:500,headers:[],body:String(x)}} e.ports[0].postMessage(r) });
  navigator.serviceWorker.startMessages?.();
  // 代替 WebSocket：畫面和同一頁的 R 直接溝通
  T.WS=class{ constructor(){ this.h=++hn; this.readyState=0; this.binaryType='blob'; this.protocol=''; this.bufferedAmount=0; this.lis={}; socks.set(this.h,this);
      this.chain=w.evalRVoid(`getOption("webr_httpuv_onWSOpen")(${this.h}, list2env(list(handle=${this.h}, HTTP_HOST="127.0.0.1", PATH_INFO="/websocket/", QUERY_STRING="", SERVER_NAME="127.0.0.1", SERVER_PORT="80")))`).then(()=>{this.readyState=1; this.fire('open',{})}).catch(e=>this.err(e)) }
    err(e){ T.out.push('WS '+e); if(/RuntimeError|RangeError/.test(String(e))) T.dead(String(e)) }
    addEventListener(t,f){(this.lis[t]??=[]).push(f)} fire(t,e){ this['on'+t]&&this['on'+t](e); (this.lis[t]||[]).forEach(f=>f(e)) }
    recv(d){ setTimeout(()=>this.fire('message',{data:d}),0) } closed(){ if(this.readyState>2)return; this.readyState=3; socks.delete(this.h); this.fire('close',{code:1000,reason:'',wasClean:true}) }
    send(m){ const bin=typeof m!=='string'; this.chain=this.chain.then(()=>bin
        ? w.evalRVoid(`getOption("webr_httpuv_onWSMessage")(${this.h}, TRUE, as.raw(m))`,{env:{m:Array.from(new Uint8Array(m.buffer||m))}})
        : w.evalRVoid(`getOption("webr_httpuv_onWSMessage")(${this.h}, FALSE, m)`,{env:{m}})).catch(e=>this.err(e)) }
    close(){ if(this.readyState>1)return; this.readyState=3; w.evalRVoid(`getOption("webr_httpuv_onWSClose")(${this.h})`).catch(()=>{}); socks.delete(this.h); this.fire('close',{code:1000,wasClean:true}) } };
  T.dead=e=>{ if(T.crashed)return; T.crashed=e; T.out.push('R 中斷 '+e); [...socks.values()].forEach(s=>s.closed()) };
  T.write=(p,b)=>w.FS.writeFile(p,b); T.read=p=>w.FS.readFile(p);
  T.errlog=async()=>{try{return new TextDecoder().decode(await w.FS.readFile('/tmp/err.log'))}catch(e){return ''}};
  // 套件與程式直接掛載，不必每次安裝
  say('載入套件…',.4);
  await w.evalRVoid('for(p in c("/ttll/lib","/ttll/prog","/work")) dir.create(p,recursive=TRUE)');
  for(const im of man.images){ const b=new Blob(await Promise.all(im.parts.map(blob))), meta=await (await blob(im.meta)).text(); await w.FS.mount('WORKERFS',{packages:[{blob:b,metadata:JSON.parse(meta)}]},im.at) }
  const dr=await kv.get('draft'), ai=await kv.get('ai.json'); if(dr) await w.FS.writeFile('/work/draft.rds',dr.data);
  await w.evalRVoid(`.libPaths(c("/ttll/lib",.libPaths())); options(mc.cores=1L, expressions=5000); Sys.setenv(TZ=tz)
    f<-tools::R_user_dir("ttll","config"); dir.create(f,recursive=TRUE,showWarnings=FALSE); if(nzchar(ai)) writeLines(ai,file.path(f,"ai.json"),useBytes=TRUE)
    if(file.exists("/work/draft.rds")) Sys.setFileTime("/work/draft.rds", as.POSIXct(dt/1000))
    invisible(xml2::read_xml('<a><b>1</b></a>')) # xml2 在 webR 直接讀檔會當掉，先讀一個字串就正常
    systemfonts::register_font("PMingLiU", plain="/ttll/prog/noto.ttf")
    .ipad_request <<- function(e, body) { r <- list2env(as.list(e), parent = emptyenv())
      con <- if (is.null(body)) rawConnection(raw(0)) else file(body, "rb"); on.exit({ close(con); if (!is.null(body)) unlink(body) })
      r$rook.input <- list(read = function(l = -1L) readBin(con, "raw", if (l < 0) 1e8 else l), read_lines = function(n = -1L) readLines(con, n, warn = FALSE), rewind = function() if (!is.null(body)) seek(con, 0))
      getOption("webr_httpuv_onRequest")(r); invisible() }`,{env:{ai:ai||'',dt:dr?dr.time:0,tz:Intl.DateTimeFormat().resolvedOptions().timeZone||'Asia/Taipei'}});
  say('開啟統計所…',.7);
  w.evalRVoid(`setwd("/ttll/prog/app"); lg<-function(t,e) cat(paste0("[",t,"] ",conditionMessage(e)),"\\n",file="/tmp/err.log",append=TRUE)
    withCallingHandlers(shiny::runApp(".", port=80, host="127.0.0.1", launch.browser=FALSE), error=function(e) if(!inherits(e,"shiny.silent.error")) lg("錯誤",e), warning=function(e) lg("警告",e))`).then(()=>T.dead('結束'),e=>T.dead(String(e)));
  for(let i=0;i<240;i++){ await new Promise(r=>setTimeout(r,250)); if(T.crashed) throw Error('程式無法啟動：'+T.crashed); if(await w.evalRBoolean('!is.null(getOption("webr_httpuv_onRequest"))')) break }
  const f=$('#f'); f.onload=()=>{ if(!f.contentWindow.Shiny){ if(!T.error){ T.error='畫面沒有載入：'+(f.contentDocument?.body?.innerText||'').slice(0,200); f.style.visibility='hidden'; $('#s').style.display=''; ask(T.error,[['重新開啟',1]]).then(()=>location.reload()) } return } f.style.visibility='visible'; $('#s').style.display='none'; T.ready=T.ready||((performance.now()-T0)/1000).toFixed(1) }; say('開啟統計所…',.9); f.src='shiny/';
}
T.auto=new URLSearchParams(location.search).has('auto');
boot().catch(e=>{ T.error=String(e); console.error(e); ask(e.message||String(e),[['重新開啟',1]]).then(()=>location.reload()) });
