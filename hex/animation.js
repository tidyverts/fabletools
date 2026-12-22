// Animates the parts named by hex/animation.R. frame(t) poses the drawing at t seconds,
// ending on the logo. ARBORS holds the centre each part turns about.

const $=i=>document.getElementById(i),set=(i,a,v)=>$(i).setAttribute(a,v);
const clamp=(x,a=0,b=1)=>Math.min(b,Math.max(a,x)),mix=(a,b,k)=>a+(b-a)*k;
const ss=k=>{k=clamp(k);return k*k*(3-2*k)},span=(t,a,b)=>ss((t-a)/(b-a));
const PI=Math.PI,TAU=2*PI,rad=PI/180;

// Timeline, in seconds
const T={ticks:[.9,1.7,2.5,3.3,4.1],handsOut:[4.6,5.3],works:[4.6,5.4],click:5,glass:[5.2,6.2],release:6.1,ramp:.7,wind:9.2,stop:10.9,bands:[9.5,10.7],dial:[5.35,5.9],end:11.7};

// Hands: a minute mark's angle, as the marks are evenly spaced along the hexagon's sides
const mark=i=>-(30-Math.atan((.5-i/10)/(Math.sqrt(3)/2))/rad);
function hands(t){
  let m=mark(5),h=-2.5;
  T.ticks.forEach((s,i)=>{
    const k=clamp((t-s)/.22),e=k<=0?0:k>=1?1:1-Math.exp(-7*k)*Math.cos(9*k)*(1-k);
    m+=(mark(4-i)-mark(5-i))*e;h+=.5*e});
  set('minute','transform',`rotate(${m} 260 300)`);set('hour','transform',`rotate(${h} 260 300)`);
  const o=1-span(t,...T.handsOut);set('hands','opacity',o);set('hands','visibility',o?'visible':'hidden')}

// Sand and clockwork share the wind-down, but the clockwork is already running when revealed
const slow=t=>1-span(t,T.wind,T.stop),speed=t=>span(t,T.release,T.release+T.ramp)*slow(t);
const DT=.005;
const tally=(f,a)=>{const c=[0];for(let t=a;t<T.stop-1e-9;t+=DT)c.push(c.at(-1)+f(t+DT/2)*DT);
  return t=>{const x=clamp((t-a)/DT,0,c.length-1),i=Math.floor(x);return mix(c[i],c[Math.min(i+1,c.length-1)],x-i)}};
const sandRun=tally(speed,T.release),total=sandRun(T.stop),progress=t=>sandRun(t)/total;
const clockRun=tally(slow,0),clockEnd=clockRun(T.stop);

// Clockwork: every angle follows from the escape wheel through the tooth counts
const bps=5;
const spin=(id,a)=>set(id,'transform',`rotate(${a} ${ARBORS[id].join(' ')})`);
const FORK=4,GRIP=26.5,LAST=200;   // fork swing each way, balance angle while the pin is in the slot, final beat
function works(t){
  const p=LAST+.5-bps*(clockEnd-clockRun(t)),n=Math.floor(p),odd=n%2;
  // The balance swings evenly about the line of centres and comes to rest on it
  const bal=(27+33*slow(t))*Math.cos(PI*p);
  // Its pin carries the fork from one banking pin to the other
  const f=clamp((1-bal/GRIP)/2);
  // Past centre, the fork unlocks the escape wheel for half a tooth
  const e=-12*(LAST-n-ss(((odd?1-f:f)-.5)*2));
  spin('ew',e);spin('fork',FORK*(2*f-1));spin('roller',bal);spin('pin',bal);spin('bal',bal);hair(bal*rad);
  const w3=-e*7/53,cw=-w3*8/96,iw=-cw*26/48,br=-iw*8/40,c1=-cw*96/14;
  const c2=date(t,c1);
  const angles={pe:e,w3,p3:w3,cw,cp:cw,iw,ip:iw,br,c1,c2};
  for(const id in angles)spin(id,angles[id]);
  spring(-cw/360)}

// Calendar: the finger slowly pushes the date wheel by a tooth, until the jumper tips
// over the next one and snaps it on. The date hand is on the date wheel's arbor
const PITCH=360/31,PUSH=18,JUMP=5.2;   // the finger's angle at the snap, and how far the wheel then jumps
const reach=a=>Math.atan2(25*Math.sin(a*rad),63.25-25*Math.cos(a*rad))/rad;
function date(t,c1){
  const beat=LAST+.5-bps*(clockEnd-clockRun(T.click)),at=12*(LAST-Math.round(beat))*7/53*8/96*96/14;
  const k=clamp((t-T.click)/.25);
  const c2=t<T.click?Math.max(-PITCH,reach(PUSH-(c1-at))-reach(PUSH)-JUMP):k<1?-JUMP*Math.exp(-6*k)*Math.cos(8*k)*(1-k):0;
  const off=Math.abs(c2/PITCH-Math.round(c2/PITCH));
  spin('jump',-7*clamp((off-.06)/.24));spin('date',c2);return c2}

// Mainspring: q turns before its rest pose. The arbor end is fixed and the outer end is
// carried round at the centre wheel's rate, slightly exaggerating the barrel's own creep
const LEAD=3*PI,R0=48.25;
function spring(q){
  const off=-TAU*q,W=TAU*4*(1-q/2.5),A=TAU*6.5*q/2.5,all=W+LEAD+A;
  const rw=R0-4.4*W/TAU,ra=11+3*A/TAU,N=Math.ceil(all/.12);
  let d='';
  for(let i=0;i<=N;i++){
    const a=all*i/N;
    const r=a<W?R0-4.4*a/TAU:a<W+LEAD?mix(rw,ra,(a-W)/LEAD):11+3*(all-a)/TAU;
    d+=(i?'L':'M')+(ARBORS.br[0]+r*Math.cos(a+.4+off)).toFixed(2)+','+(ARBORS.br[1]+r*Math.sin(a+.4+off)).toFixed(2)}
  set('spring','d',d)}

// Hairspring: the outer end is held by the stud and the inner end turns with the balance
function hair(b){
  let d='';
  for(let i=0;i<=170;i++){
    const u=i/170,r=6+24*u,a=80*rad+4.25*TAU*u+b*(1-u);
    d+=(i?'L':'M')+(ARBORS.bal[0]+r*Math.cos(a)).toFixed(2)+','+(ARBORS.bal[1]+r*Math.sin(a)).toFixed(2)}
  set('hair','d',d)}

// Glass: the top bulb's outline, and its wall height at each x
const bez=(a,b,c,d,t)=>{const m=1-t;return m**3*a+3*m*m*t*b+3*m*t*t*c+t**3*d};
const wall=[...Array(81)].map((_,i)=>[bez(186,186,252,256,i/80),bez(92,170,204,246,i/80)]);
const bulb=[...wall,...wall.map(([x,y])=>[520-x,y]).reverse()];
const wx=y=>{let i=1;while(i<80&&wall[i][1]<y)i++;const [a,b]=[wall[i-1],wall[i]];return mix(a[0],b[0],clamp((y-a[1])/(b[1]-a[1])))};
const wy=x=>{x=x>260?520-x:x;if(x>=256)return 246;let i=1;while(i<80&&wall[i][0]<x)i++;const [a,b]=[wall[i-1],wall[i]];return mix(a[1],b[1],clamp((x-a[0])/(b[0]-a[0]||1)))};
const area=q=>Math.abs(q.reduce((s,[x,y],i)=>{const [u,v]=q[(i+1)%q.length];return s+x*v-u*y},0))/2;
const path=q=>'M'+q.map(p=>p[0].toFixed(2)+','+p[1].toFixed(2)).join('L');

// Top sand surface: flat at m=0, and the logo's seasonal series on a sunken level at m=1
const noise=[.3,-.5,.8,-.2,.1,-.7,.6,.2,-.4,.5,-.1,.4,-.6,.3,0,-.3];
function surface(yb,m,s){
  const x0=wx(yb),q=[];
  for(let i=0;i<=40;i++){
    const u=i/40,level=30*(1-(2*u-1)**2);
    const season=-6*Math.cos(TAU*5*u)+(i>0&&i<40?2*noise[(i+4)%16]:0);
    q.push([x0+(520-2*x0)*u,yb-6*s+level*m-season*s])}
  return q}
function under(q){
  let s=0;
  for(let i=1;i<q.length;i++)for(let j=0;j<4;j++){
    const k=(j+.5)/4,x=mix(q[i-1][0],q[i][0],k),y=mix(q[i-1][1],q[i][1],k);
    s+=Math.max(0,wy(x)-y)*(q[i][0]-q[i-1][0])/4}
  return s}
const solve=(f,a,b)=>{for(let i=0;i<26;i++){const m=(a+b)/2;f(m)?a=m:b=m}return(a+b)/2};
const LEFT=under(surface(147,1,1)),PILE=68*26*Math.sqrt(TAU);

// Sand held level against gravity while the glass turns: the bulb cut by a horizontal line
function levelled(a){
  const nx=Math.sin(a*rad),ny=Math.cos(a*rad),h=([x,y])=>x*nx+y*ny;
  const cut=c=>{const o=[];bulb.forEach((p,i)=>{const q=bulb[(i+1)%bulb.length],u=h(p)-c,v=h(q)-c;
    if(u>=0)o.push(p);if(u*v<0){const k=u/(u-v);o.push([mix(p[0],q[0],k),mix(p[1],q[1],k)])}});return o};
  const hs=bulb.map(h);
  return cut(solve(c=>area(cut(c))>LEFT+PILE,Math.min(...hs),Math.max(...hs)))}

const landed=T.release+.35,p0=progress(landed);
const bell=(s,h,a,b)=>{const q=[[a,398]];for(let i=0;i<=120;i++){const x=mix(a,b,i/120);q.push([x,398-h*Math.exp(-.5*((x-260)/s)**2)])}q.push([b,398]);return path(q)+'Z'};
function sand(t,P){
  const turn=clamp((t-T.glass[0])/(T.glass[1]-T.glass[0])),e=1-(1-turn**1.6)**4;
  const rot=-180*(1-e);
  set('glass','transform',`translate(260 ${300-40*e}) rotate(${rot}) scale(${Math.max(e,.0001)}) translate(-260 -260)`);
  set('glass','visibility',turn>0?'visible':'hidden');
  if(t<T.release){
    // The surface trails the turn slightly, then settles
    set('top','d',path(levelled(rot-14*(1-turn)*Math.sin(PI*turn)**2))+'Z');set('surf','opacity',0)
  }else{
    const m=span(P,.05,.9),s=span(P,.2,1),want=LEFT+PILE*(1-P);
    const yb=solve(y=>under(surface(y,m,s))>want,92,200),q=surface(yb,m,s);
    set('top','d',path([[181,yb],...q,[339,yb],[334,250],[186,250]])+'Z');
    set('surf','d',path(q));set('surf','opacity',span(P,.08,.5))}
  // Pile: a bell of constant steepness that widens as sand arrives
  const k=Math.sqrt(clamp((P-p0)/(1-p0))),sd=Math.max(26*k,.01),ht=68*k,b=span(t,...T.bands);
  set('pile','d',bell(sd,ht,180,340));
  const z8=1.2815516*sd,z5=.6744898*sd;
  set('tails','d',bell(sd,ht,180,260-z8)+bell(sd,ht,260+z8,340));set('mid','d',bell(sd,ht,260-z5,260+z5));
  set('tails','opacity',b);set('mid','opacity',b);
  // Stream
  const fall=clamp((t-T.release)/.35),foot=mix(244,400-ht,fall*fall),d=`M260,244L260,${foot}`;
  set('stream','d',d);set('grains','d',d);set('stream','opacity',t>T.release?1:0);
  set('grains','opacity',.8*speed(t));set('grains','stroke-dashoffset',-P*total*190)}

function frame(t){
  const P=progress(t);
  hands(t);
  set('works','opacity',span(t,...T.works));
  works(t);sand(t,P);
  set('dial','opacity',1-span(t,...T.dial))}
