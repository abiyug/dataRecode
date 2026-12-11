// Curve motif, scroll reveal, swipers, copy buttons. Content stays visible without JS.
(function(){
const NS='http://www.w3.org/2000/svg', reduce=matchMedia('(prefers-reduced-motion: reduce)').matches;
// the logo-curve motif: k normal curves + gold median (6th of 11 sorted values: the same zigzag median)
function draw(svg){
 const vb=svg.viewBox.baseVal, W=vb.width, H=vb.height, type=svg.dataset.curves, tone=svg.dataset.tone||'paper';
 const cfg={mini:{k:5,sd:3,sp:1,lw:1.3,mw:2.2,pad:1},divider:{k:11,sd:3,sp:1,lw:1,mw:2,pad:3,range:90},art:{k:11,sd:3,sp:1,lw:1.2,mw:2.6,pad:6},closer:{k:11,sd:3,sp:1,lw:1.4,mw:3.2,pad:4}}[type];
 const stroke={paper:'#A9AEB3',navy:'#F5F5F0',ink:'#F5F5F0'}[tone], op={paper:type==='divider'?.7:.9,navy:type==='mini'?.9:.38,ink:.3}[tone];
 const R=cfg.range||15, N=type==='divider'?901:161, xs=[...Array(N)].map((_,i)=>-R+2*R*i/(N-1)), k=cfg.k, mid=(k-1)/2;
 const sx=x=>(x+R)/(2*R)*W, sy=v=>H-cfg.pad-v*(H-2*cfg.pad);
 const all=[];
 for(let i=0;i<k;i++){const m=(-5+10*i/(k-1))*cfg.sp/ (type==='divider'?1:1);
  const ys=xs.map(x=>Math.exp(-.5*((x-m)/cfg.sd)**2));all.push(ys);
  const p=document.createElementNS(NS,'path');p.setAttribute('d','M'+xs.map((x,j)=>sx(x).toFixed(1)+','+sy(ys[j]).toFixed(1)).join('L'));
  p.setAttribute('fill','none');p.setAttribute('stroke',stroke);p.setAttribute('stroke-opacity',op);p.setAttribute('stroke-width',cfg.lw);p.setAttribute('vector-effect','non-scaling-stroke');svg.appendChild(p);}
 const med=xs.map((x,j)=>all.map(a=>a[j]).sort((a,b)=>a-b)[mid]);
 const g=document.createElementNS(NS,'path');g.setAttribute('d','M'+xs.map((x,j)=>sx(x).toFixed(1)+','+sy(med[j]).toFixed(1)).join('L'));
 g.setAttribute('fill','none');g.setAttribute('stroke',tone==='paper'?'#C8692B':'#FFCE38');g.setAttribute('stroke-width',cfg.mw);g.setAttribute('stroke-linejoin','round');g.setAttribute('vector-effect','non-scaling-stroke');
 if(type==='divider'){g.setAttribute('stroke-opacity','.8');}
 svg.appendChild(g);
 if(!reduce&&(type==='divider'||type==='closer'||type==='art')){svg.querySelectorAll('path').forEach(p=>{p.setAttribute('pathLength','1');p.style.strokeDasharray='1';p.style.strokeDashoffset='1';p.style.transition='stroke-dashoffset 2.4s ease';});svg.classList.add('rv-draw');}
}
document.querySelectorAll('svg[data-curves]').forEach(draw);
// scroll reveal
const els=document.querySelectorAll('.rv, .rv-draw');
const show=e=>{e.classList.add('in');if(e.classList.contains('rv-draw'))e.querySelectorAll('path').forEach(p=>p.style.strokeDashoffset='0');e.querySelectorAll('.rv-draw').forEach(s=>s.querySelectorAll('path').forEach(p=>p.style.strokeDashoffset='0'));};
if(reduce||!('IntersectionObserver' in window)){els.forEach(show);}
else{const io=new IntersectionObserver(es=>es.forEach(en=>{if(en.isIntersecting){show(en.target);io.unobserve(en.target);}}),{rootMargin:'0px 0px -8% 0px',threshold:.12});els.forEach(e=>io.observe(e));}
// services scroller progress (mobile)
const sg=document.getElementById('svcgrid'),bar=document.getElementById('swbar'),swn=document.getElementById('swn');
if(sg&&bar&&swn)sg.addEventListener('scroll',()=>{const c=sg.children,n=c.length;let i=0,best=1e9;[...c].forEach((el,j)=>{const d=Math.abs(el.offsetLeft-sg.scrollLeft-20);if(d<best){best=d;i=j;}});bar.style.left=(i/n*100)+'%';swn.textContent=String(i+1).padStart(2,'0')+' / 0'+n;},{passive:true});
// read more (products, mobile)
document.querySelectorAll('.more').forEach(b=>b.addEventListener('click',()=>{const d=document.getElementById(b.dataset.for);d.classList.toggle('open');b.textContent=d.classList.contains('open')?'Show less':'Read more';}));
// more notes
const mb=document.getElementById('morebtn'),ps=document.getElementById('posts');
if(mb&&ps)mb.addEventListener('click',()=>{const o=ps.classList.toggle('open');mb.textContent=o?'Fewer notes':'More notes';mb.setAttribute('aria-expanded',o);if(o)ps.querySelectorAll('.post,.icard').forEach(show);});
// top bar: mobile menu
const tb=document.getElementById('topbar'),tm=tb&&tb.querySelector('.tmenu');
if(tm){tm.addEventListener('click',e=>{e.preventDefault();const o=tb.classList.toggle('open');tm.setAttribute('aria-expanded',o);});tb.querySelectorAll('.tpanel a').forEach(a=>a.addEventListener('click',()=>{tb.classList.remove('open');tm.setAttribute('aria-expanded','false');}));}
// floating Home / Top control
const fn=document.getElementById('floatnav');
if(fn){const t=()=>fn.classList.toggle('show',scrollY>560);addEventListener('scroll',t,{passive:true});t();
 fn.querySelector('.ft').addEventListener('click',e=>{e.preventDefault();scrollTo({top:0,behavior:reduce?'auto':'smooth'});if(history.replaceState)history.replaceState(null,'',location.pathname+location.search);});}
})();
