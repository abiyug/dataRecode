// dataRecode hero: 11 normal curves (means -5..5, sd 3) + the zigzag median (6th of 11 sorted values),
// the same model as the R ggdist logo. Pure JS/SVG; respects prefers-reduced-motion.
(function(){
// [label, headline, sub-line, hold in ms]. Each slide is fully visible for HOLD, plus a 0.9 s fade out and 0.9 s fade in.
const HOLD=5500, FADE=900;
const S=[
 ["01 / Enterprise AI & language models","Put language models to work, in house or in the cloud.","Private, in-house deployments for data that must stay on your systems, and cloud AI chosen for your data and security needs.",HOLD+500],
 ["02 / Multilingual & domain AI workflows","Reach every user in their own language.","Translation and localisation for AI answers and reports, including low-resource languages, on open translation models.",HOLD],
 ["03 / Retrieval over your own data","Get answers from your own knowledge.","AI that retrieves the right documents and datasets before it answers.",HOLD],
 ["04 / Decision intelligence & interactive analytics","Turn questions into evidence.","Analysis, modelling and interactive dashboards that show where to act.",HOLD],
 ["05 / Visualization & automated reporting","Show findings people can act on.","Charts, maps and automated reports, tailored to each audience.",HOLD],
 ["06 / Data architecture & engineering","Make your data reliable before AI uses it.","Pipelines, catalogues and automated checks, so every model starts from trustworthy inputs.",HOLD],
 ["07 / Custom analytics apps & open-source R","Tools built around the way you work.","Tailored analytics software and Shiny apps, plus R packages we share openly.",HOLD],
 ["dataRecode™ · Data insights, at your fingertips.","dataRecode: data analytics and AI that turn your data into clear decisions.","Request a demo: info@datarecode.com",HOLD+1000]
];
const svg=document.getElementById('curves'),NS='http://www.w3.org/2000/svg',W=640,H=300,K=11,N=301,PAD=10;
const reduce=matchMedia('(prefers-reduced-motion: reduce)').matches;
const g=document.createElementNS(NS,'g');svg.appendChild(g);
const paths=[];for(let i=0;i<K;i++){const p=document.createElementNS(NS,'path');p.setAttribute('fill','none');p.setAttribute('stroke','#F5F5F0');p.setAttribute('stroke-width','1.6');p.setAttribute('stroke-linecap','round');p.setAttribute('pathLength','1');g.appendChild(p);paths.push(p);}
const hi=document.createElementNS(NS,'path');hi.setAttribute('fill','none');hi.setAttribute('stroke','#FF8D3F');hi.setAttribute('stroke-width','3');hi.setAttribute('stroke-linecap','round');svg.appendChild(hi);
const med=document.createElementNS(NS,'path');med.setAttribute('fill','none');med.setAttribute('stroke','#FFCE38');med.setAttribute('stroke-width','4.5');med.setAttribute('stroke-linejoin','round');med.setAttribute('stroke-linecap','round');med.setAttribute('pathLength','1');svg.appendChild(med);
const sx=x=>PAD+(x+15)/30*(W-2*PAD), sy=v=>H-PAD-v*(H-2*PAD-6);
const xs=[...Array(N)].map((_,i)=>-15+30*i/(N-1));
const ease=t=>t<0?0:t>1?1:t*t*(3-2*t);
let slide=0,hiIdx=5,conv=0,convT=0,hiA=0,hiT=0;
function ys(m,sd){return xs.map(x=>Math.exp(-.5*((x-m)/sd)**2));}
function d(pts){return 'M'+pts.map(p=>p[0].toFixed(1)+','+p[1].toFixed(1)).join('L');}
function frame(ms){
 const t=ms/1000, intro=reduce?1:ease(t/2.4), medIn=reduce?1:ease((t-1.8)/2.2);
 conv+= ((slide===S.length-1?1:0)-conv)*0.02; hiA+=(hiT-hiA)*0.04;
 const spread=(1+.06*Math.sin(2*Math.PI*t/10))*(1-conv)+.12*conv, sd=3+.18*Math.sin(2*Math.PI*t/7.5), shift=.6*Math.sin(2*Math.PI*t/17.5)*(1-conv);
 const all=[];
 for(let i=0;i<K;i++){const m=(-5+i)*spread+shift,y=ys(m,sd);all.push(y);
  paths[i].setAttribute('d',d(xs.map((x,j)=>[sx(x),sy(y[j])])));
  const r=reduce?1:ease((t-i*.15)/1.2);paths[i].setAttribute('stroke-dasharray',r+' 1');
  paths[i].setAttribute('stroke-opacity',(0.85-0.5*medIn+0.3*conv).toFixed(2));}
 const mp=[];for(let j=0;j<N;j++){const v=all.map(a=>a[j]).sort((a,b)=>a-b)[5];mp.push([sx(xs[j]),sy(v)]);}
 med.setAttribute('d',d(mp));med.setAttribute('stroke-dasharray',medIn+' 1');
 hi.setAttribute('d',d(xs.map((x,j)=>[sx(x),sy(all[hiIdx][j])])));hi.setAttribute('stroke-opacity',((1-conv)*(intro>.99?0.9*hiA:0)).toFixed(2));
 if(!reduce)requestAnimationFrame(frame);
}
const dots=document.getElementById('dots');for(let i=0;i<S.length-1;i++)dots.appendChild(document.createElement('i'));
const card=document.getElementById('card'),lab=document.getElementById('lab'),hl=document.getElementById('hl'),sb=document.getElementById('sb');
function show(i,first){const s=S[i];card.classList.add('out');hiT=0;
 setTimeout(()=>{slide=i;lab.textContent=s[0];hl.textContent=s[1];sb.textContent=s[2];card.classList.remove('out');
  hiIdx=(i*4)%K;hiT=1;[...dots.children].forEach((e,j)=>e.classList.toggle('on',j===i));},(reduce||first)?0:FADE);
 if(!reduce)setTimeout(()=>show((i+1)%S.length),s[3]+((reduce||first)?0:FADE)+FADE);}
const q=new URLSearchParams(location.search);const start=+(q.get('slide')||0);
show(start,true);requestAnimationFrame(frame);if(reduce)frame(4000);
})();
