-- | Self-contained playback. Geometry is shared by all samples. Each part
-- receives a rigid transform, with no interpolation across failed poses.
module Coscad.Mechanism.View (motionPage) where

import Coscad.Json
import Coscad.Mesh.Indexed

motionPage :: [(String,IndexedMesh)] -> JValue -> String
motionPage meshes report = unlines
  [ "<!doctype html><meta charset=utf-8><meta name=viewport content='width=device-width,initial-scale=1'><title>CoScad · Motion</title>"
  , "<style>body{margin:0;background:#111b27;color:#edf6ff;font:16px system-ui}main{max-width:1100px;margin:auto;padding:2vw}header,nav{display:flex;align-items:center;gap:1em}header{justify-content:space-between}h1{font-size:22px}canvas{width:100%;height:55vh;background:#192837;touch-action:none;cursor:grab;border-radius:12px}button{background:#8ee4cf;color:#132935;border:0;border-radius:7px;padding:10px 20px;font:inherit}input{flex:1;accent-color:#8ee4cf}nav{margin:15px 0}#values{white-space:pre-wrap;font:15px monospace;line-height:1.7}small{color:#adbdca}</style>"
  , "<main><header><h1>CoScad / Motion</h1><small>Drag to orbit · scroll to zoom</small></header><canvas id=c></canvas>"
  , "<nav><button id=play>Play</button><input type=range id=step aria-label='Sample' value=0 min=0><output id=counter></output></nav><div id=values></div></main>"
  , "<script>const data=" ++ safe report ++ ", meshes=" ++ safe (JArray (map mesh meshes)) ++ ";"
  , "const $=id=>document.getElementById(id),c=$('c'),g=c.getContext('2d'),slider=$('step'),ss=data.samples;"
  , "let i=0,yaw=-.22,pitch=.58,zoom=1,playing=false,last=0;slider.max=ss.length-1;"
  , "const dot=(a,b)=>a[0]*b[0]+a[1]*b[1]+a[2]*b[2],sub=(a,b)=>a.map((v,k)=>v-b[k]);"
  , "function move(p,m){return m[3].map((v,k)=>v+dot(p,m[k]))}"
  , "let min=[Infinity,Infinity,Infinity],max=min.map(v=>-v);"
  , "for(const m of meshes){const lo=[Infinity,Infinity,Infinity],hi=lo.map(v=>-v);for(const p of m.v)p.forEach((v,k)=>{lo[k]=Math.min(lo[k],v);hi[k]=Math.max(hi[k],v)});for(const s of ss)for(let b=0;b<8;b++)move(lo.map((v,k)=>b&(1<<k)?hi[k]:v),s.poses[m.name]).forEach((v,k)=>{min[k]=Math.min(min[k],v);max[k]=Math.max(max[k],v)})}"
  , "const centre=min.map((v,k)=>(v+max[k])/2),extent=Math.hypot(...sub(max,min));"
  , "function draw(){const s=ss[i];if(!s)return;const d=Math.min(2,window.devicePixelRatio||1),w=c.width=Math.round(c.clientWidth*d),h=c.height=Math.round(c.clientHeight*d);"
  , "const sy=Math.sin(yaw),cy=Math.cos(yaw),sp=Math.sin(pitch),cp=Math.cos(pitch),scale=zoom*Math.min(w*.84,h*1.35)/extent;"
  , "function project(p){const [x,y,z]=sub(p,centre),t=x*sy+y*cy;return [w/2+scale*(x*cy-y*sy),h/2-scale*(t*cp+z*sp),scale*(z*cp-t*sp)]}"
  -- Depth per pixel keeps a large base triangle from occluding links
  -- above it when the assembly is viewed obliquely.
  , "const img=g.createImageData(w,h),pixel=img.data,depth=new Float32Array(w*h).fill(-Infinity);"
  , "const colors=[[113,174,229],[255,188,82],[84,226,194],[199,127,248],[202,230,93],[249,132,174]];"
  , "const bad=new Set(s.pairs.filter(p=>p.collision).flatMap(p=>p.parts));"
  , "for(const [j,m] of meshes.entries()){"
  , "  const color=bad.has(m.name)?[255,83,72]:colors[j%colors.length];"
  , "  const points=m.v.map(p=>project(move(p,s.poses[m.name])));"
  , "  for(const [a,b,c] of m.f){"
  , "    const A=points[a],B=points[b],C=points[c],u=sub(B,A),v=sub(C,A),nz=u[1]*v[0]-u[0]*v[1];"
  , "    if(nz<=1e-9)continue;"
  , "    const nx=u[2]*v[1]-u[1]*v[2],ny=u[0]*v[2]-u[2]*v[0];"
  , "    const light=.62+.41*(nz-.35*nx-.45*ny)/Math.hypot(nx,ny,nz);"
  , "    const [r,g,bv]=color.map(x=>x*light);"
  , "    const x0=Math.max(0,Math.floor(Math.min(A[0],B[0],C[0]))),x1=Math.min(w,Math.ceil(Math.max(A[0],B[0],C[0])));"
  , "    const y0=Math.max(0,Math.floor(Math.min(A[1],B[1],C[1]))),y1=Math.min(h,Math.ceil(Math.max(A[1],B[1],C[1])));"
  , "    for(let y=y0;y<y1;y++)for(let x=x0;x<x1;x++){"
  , "      const dx=x+.5-A[0],dy=y+.5-A[1],l=(dy*v[0]-dx*v[1])/nz,k=(dx*u[1]-dy*u[0])/nz;"
  , "      if(l<0||k<0||l+k>1)continue;"
  , "      const z=A[2]+l*u[2]+k*v[2],idx=y*w+x;"
  , "      if(z<=depth[idx])continue;"
  , "      depth[idx]=z;const ptr=4*idx;pixel[ptr]=r;pixel[ptr+1]=g;pixel[ptr+2]=bv;pixel[ptr+3]=255;"
  , "    }"
  , "  }"
  , "}"
  , "g.putImageData(img,0,0);"
  , "slider.value=i;$('counter').textContent=(i+1)+' / '+ss.length;"
  , "const warning=[...bad,...s.limits_exceeded].join(', ');$('values').textContent=Object.entries(s.joints).map(([k,v])=>k+' '+v.toFixed(2)+' '+data.units[k]).join('    ')+'\\nDrive effort '+s.effort.toFixed(4)+' '+data.effort_unit+'    Peak '+data.peak_abs_effort.toFixed(4)+' '+data.effort_unit+(warning?'    Check '+warning:'')+(data.failed_step?'\\n'+data.failed_step.reason:'')}"
  , "function tick(t){if(!playing)return;if(t-last>80){last=t;i=(i+1)%ss.length;draw()}requestAnimationFrame(tick)}"
  , "$('play').onclick=()=>{playing=!playing;$('play').textContent=playing?'Pause':'Play';if(playing)requestAnimationFrame(tick)};slider.oninput=()=>{i=+slider.value;draw()};"
  , "c.onpointerdown=e=>c.setPointerCapture(e.pointerId);c.onpointermove=e=>{if(c.hasPointerCapture(e.pointerId)){yaw+=e.movementX*.01;pitch+=e.movementY*.01;draw()}};"
  , "c.onwheel=e=>{e.preventDefault();zoom=Math.min(8,Math.max(.2,zoom*Math.exp(-e.deltaY*.001)));draw()};window.onresize=draw;draw()</script>"
  ]
  where
    safe = concatMap (\c -> if c=='<' then "\\u003c" else [c]) . encode
    triple f (x,y,z) = JArray (map f [x,y,z])
    mesh (name,m) = JObject [("name",JString name),("v",JArray (map (triple JNumber) (indexedVertices m))),
                              ("f",JArray (map (triple (JNumber . fromIntegral)) (indexedFaces m)))]
