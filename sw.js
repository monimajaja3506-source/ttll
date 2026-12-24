// 離線與跨來源隔離：已安裝的檔案一律從 iPad 上讀；/shiny/ 的請求交給主頁面裡的 R
const C='ttll-files', BASE=new URL('./',self.location).pathname; let man=null;
const TYPE={html:'text/html; charset=utf-8',js:'text/javascript',mjs:'text/javascript',wasm:'application/wasm',so:'application/wasm',json:'application/json',css:'text/css',png:'image/png',webmanifest:'application/manifest+json',svg:'image/svg+xml'};
self.addEventListener('install',()=>self.skipWaiting());
self.addEventListener('activate',e=>e.waitUntil(self.clients.claim()));
self.addEventListener('message',e=>{ if(e.data==='manifest') man=null });
const iso=(h)=>{h.set('Cross-Origin-Opener-Policy','same-origin');h.set('Cross-Origin-Embedder-Policy','require-corp');h.set('Cross-Origin-Resource-Policy','same-origin');return h};
async function getMan(){ if(man) return man; const r=await (await caches.open(C)).match(BASE+'__manifest'); if(!r) return null; const j=await r.json(); return man=new Map(j.files.map(f=>[f.p,f])); }
self.addEventListener('fetch',e=>{
  const u=new URL(e.request.url); if(u.origin!==location.origin||!u.pathname.startsWith(BASE)) return;
  const p=decodeURIComponent(u.pathname.slice(BASE.length));
  if(p.startsWith('shiny/')) return e.respondWith(toR(e.request,p.slice(5),u.search));
  const head=e.request.method==='HEAD'; if(!head&&e.request.method!=='GET') return;
  e.respondWith((async()=>{
    if(!u.searchParams.has('net')){ const m=await getMan(), f=m&&m.get(p===''?'index.html':p), h=f&&f.h;
      if(h){ const r=await (await caches.open(C)).match(BASE+'__h/'+h); if(r) return new Response(head?null:r.body,{headers:iso(new Headers({'Content-Length':String(f.n),'Content-Type':TYPE[p===''?'html':p.split('.').pop()]||'application/octet-stream'}))}); } }
    const r=await fetch(e.request); if(r.type==='opaque'||r.redirected||[204,304].includes(r.status)) return r;
    return new Response(head?null:r.body,{status:r.status,headers:iso(new Headers(r.headers))});
  })());
});
async function toR(req,path,query){
  const cs=await self.clients.matchAll({type:'window',includeUncontrolled:true}), host=cs.find(c=>{const q=new URL(c.url).pathname; return q===BASE||q===BASE+'index.html'});
  if(!host) return new Response('no host',{status:503});
  const body=['GET','HEAD'].includes(req.method)?null:new Uint8Array(await req.arrayBuffer());
  const ch=new MessageChannel(), p=new Promise(r=>ch.port1.onmessage=m=>r(m.data));
  host.postMessage({type:'http',method:req.method,path,query,headers:[...req.headers],body},[ch.port2]);
  const r=await p; return new Response([204,304].includes(r.status)?null:r.body,{status:r.status,headers:iso(new Headers(r.headers))});
}
