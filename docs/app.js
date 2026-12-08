/* The Million-Dollar Aisle
   One canvas of 2,446 dots (one per household) that regroup into a new chart for every
   section of the story. All numbers are read from data/households.json and
   data/summary.json, which R/07_export_site.R writes from the analysis output. */
(function(){
'use strict';
var RM=matchMedia('(prefers-reduced-motion: reduce)').matches;
function fail(msg){var e=document.createElement('p');e.className='err';e.innerHTML=msg+' The <a href="report.html">full report</a> has everything.';document.body.appendChild(e)}
function getJSON(u){return fetch(u).then(function(r){if(!r.ok)throw new Error(u);return r.json()})}
Promise.all([getJSON('data/households.json'),getJSON('data/summary.json')])
  .then(function(r){start(r[0],r[1])})
  .catch(function(){fail('The data files did not load.')});

function start(D,SUM){
var N=D.segment.length,SG=SUM.segments,NS=SG.length,MO=SUM.months,B=SUM.budget,DS=SUM.design,SEG=D.segment;
/* segment colours: the same hues as the report's figures, stepped for the dark surface */
var COL=['#3d93f0','#06b092','#ee4a4a','#d6a400','#9887ef','#e6558f'],INK='#f4eadd',DIM='#b3a297',BG='#0d070b',HOT='#ff6a48',AMB='#ffc67a';
var MONO='"JetBrains Mono",ui-monospace,"SF Mono",Menlo,Consolas,"Liberation Mono",monospace';
var cv=document.getElementById('stage'),ctx=cv.getContext('2d');
var PI=Math.PI,sin=Math.sin,cos=Math.cos,min=Math.min,max=Math.max,abs=Math.abs,floor=Math.floor,round=Math.round;
function cl(v){return v<0?0:v>1?1:v}
function sm(v){v=cl(v);return v*v*(3-2*v)}
function fmt(n){return round(n).toLocaleString('en-US')}
function pct(v,d){return (v*100).toFixed(d==null?1:d)+'%'}
function usd(n){return '$'+fmt(n)}
function usd2(n){return '$'+n.toFixed(2)}
function usdk(n){return '$'+fmt(n/1000)+'K'}
function money(n){var a=abs(n);return(n<0?'\u2212':'')+(a>=999500?'$'+(a/1e6).toFixed(2)+'M':usdk(a))}

/* ---------- data ---------- */
var S=SG.map(function(g){return{name:g.segment,households:g.households,household_share:g.pct_households,sales_share:g.sales_share,
  return_rate:g.return_rate,not_returned:g.not_returned,monthly_spend:[]}});
var segIndex={};S.forEach(function(g,i){segIndex[g.name]=i});
SUM.monthly.forEach(function(m){S[segIndex[m.segment]].monthly_spend[m.month-1]=m.spend_per_household});
var REC=B.recommended,TEST=B.test_design,SET=B.settings;
var strat={};B.strategies.forEach(function(r){strat[r.strategy]=r});
function shares(r){return S.map(function(g){return r[g.name]})}
var PICK=[
  ['Recommended (simulation optimum, 1% steps)','Recommended'],
  ['Equal per household','Same for every household'],
  ['Status quo (past campaign targeting)','Like past campaigns'],
  ['Most likely to return first','Most likely to return'],
  ['Least likely to return first','Least likely to return']
].filter(function(p){return strat[p[0]]}).map(function(p){var r=strat[p[0]];return{label:p[1],eff:r.efficiency,shares:shares(r),pays:r.prob_pays_back}});
var allIn=B.strategies.filter(function(r){return r.strategy.indexOf('All in:')===0}).sort(function(a,b){return b.efficiency-a.efficiency})[0];
var MARK=PICK.map(function(p,i){return{label:i?p.label:'Recommended split',eff:p.eff,hot:!i}});
if(allIn)MARK.push({label:'Everything on one segment, best case',eff:allIn.efficiency});
MARK.sort(function(a,b){return b.eff-a.eff});
var sens={};B.sensitivity.forEach(function(r){sens[r.parameter+'.'+r.half]=r});

/* ---------- the response model of R/06_budget.R, for one scenario at a time ----------
   extra sales of a segment = cap * (1 - exp(-(dollars per household / kappa_s) ^ shape))
   cap = responders * (delta * revenue at risk + gamma * headroom), summed over its households.
   Inputs are the exported segment tables; the three sliders set kappa, delta and gamma and the
   other unknowns sit at the middle of their ranges. */
var SI=B.segment_inputs,TREAT=SET.panel_factor*(1-SET.control_share),RNG={},meanSpend=0;
B.ranges.forEach(function(r){RNG[r.parameter]=r});
SI.forEach(function(g){meanSpend+=g.annual_spend*g.households/N});
function midOf(p){return(RNG[p].low+RNG[p].high)/2}
var SIM={kappa:Math.sqrt(RNG.kappa.low*RNG.kappa.high),delta:midOf('delta'),gamma:midOf('gamma'),
         theta:midOf('theta'),shape:midOf('shape'),lambda:midOf('lambda'),margin:SET.margin_mid},
    simOut={gain:[],best:[],sales:0,net:0,ratio:1};
function simRun(){
  var U=round(1/SET.step),g=[],s,k,u,dp,from,cap,kap,r,x,v;
  for(s=0;s<NS;s++){
    r=SIM.lambda*SET.r_pooled+(1-SIM.lambda)*(1+SI[s].redeemers)/(2+SI[s].recipients);
    cap=r*(SIM.delta*SI[s].at_risk_per_hh+SIM.gamma*SI[s].headroom_per_hh)*SI[s].households*TREAT;
    kap=SIM.kappa*Math.pow(SI[s].annual_spend/meanSpend,SIM.theta);
    x=function(share){return cap*(1-Math.exp(-Math.pow(SET.budget*share/(SI[s].households*TREAT)/kap,SIM.shape)))};
    simOut.gain[s]=x(REC[s].share);g.push([]);for(k=0;k<=U;k++)g[s].push(x(k*SET.step));
  }
  /* the best split for this one scenario, in the same 5% steps: a small dynamic programme */
  dp=[g[0].slice()];from=[];
  for(s=1;s<NS;s++){dp.push([]);from.push([]);
    for(u=0;u<=U;u++){v=-1;for(k=0;k<=u;k++)if(dp[s-1][u-k]+g[s][k]>v){v=dp[s-1][u-k]+g[s][k];from[s-1][u]=k}dp[s].push(v)}}
  u=U;for(s=NS-1;s>0;s--){simOut.best[s]=from[s-1][u]*SET.step;u-=from[s-1][u]}simOut.best[0]=u*SET.step;
  simOut.sales=0;for(s=0;s<NS;s++)simOut.sales+=simOut.gain[s];
  simOut.net=simOut.sales*SIM.margin-SET.budget;simOut.ratio=simOut.sales/max(dp[NS-1][U],simOut.sales);
}
simRun();

/* ---------- numbers in the text ---------- */
var V={
  budget:usd(SET.budget),households:fmt(DS.households),rows:(DS.transaction_rows/1e6).toFixed(2)+' million',
  pc3cum:pct(SUM.pca.variance[2].cum_var,0),slip_ratio:pct(SUM.slipping_rule.momentum_ratio,0),
  top2_hh:pct(S[0].household_share+S[1].household_share,0),top2_sales:pct(S[0].sales_share+S[1].sales_share,0),
  ng_hh:pct(S[5].household_share,0),ng_sales:pct(S[5].sales_share,1),
  slip_jan:usd(S[2].monthly_spend[0]),slip_sep:usd(S[2].monthly_spend[8]),slip_return:pct(S[2].return_rate,0),
  auc:SUM.logistic.auc_test.toFixed(3),auc_pct:pct(SUM.logistic.auc_test,0),
  not_returned:fmt(DS.not_returned),nonret_sales:pct(DS.sales_share_of_non_returners,2),
  n_splits:fmt(SET.n_splits),n_draws:fmt(SET.n_draws),step:pct(SET.step,0),
  dot_dollars:usd(SET.budget/N),pays_back:pct(PICK[0].pays,1),weeks:DS.test_weeks,n_seg:NS,
  test_ok:TEST.filter(function(r){return r.detectable_lift<r.breakeven_sales}).length
};
[].forEach.call(document.querySelectorAll('[data-v]'),function(n){var k=n.getAttribute('data-v');if(V[k]!=null)n.textContent=V[k]});

(function(){
  var h='',s;
  for(s=0;s<NS;s++)h+='<div><i style="--c:'+COL[s]+'"></i><span>'+S[s].name+'</span><u></u><b>'+fmt(S[s].households)+'</b></div>';
  h+='<div class="tot"><span>Households</span><u></u><b>'+fmt(DS.households)+'</b></div>';
  document.getElementById('rcpt').innerHTML=h;
  h='<tr><th>Per household</th><th>Sales needed to break even</th><th>Lift the test can see</th></tr>';
  for(s=0;s<NS;s++)h+='<tr><td><i style="--c:'+COL[s]+'"></i>'+S[s].name+'</td><td><b>'+usd2(TEST[s].breakeven_sales)+'</b></td><td><b>'+usd2(TEST[s].detectable_lift)+'</b></td></tr>';
  document.getElementById('test').innerHTML=h;
})();

/* ---------- seeded random so the picture is the same on every load ---------- */
var sd=20171;
function rnd(){sd=sd+0x6D2B79F5|0;var t=Math.imul(sd^sd>>>15,1|sd);t=t+Math.imul(t^t>>>7,61|t)^t;return((t^t>>>14)>>>0)/4294967296}
function gs(){return(rnd()+rnd()+rnd()+rnd()-2)/.577}

/* glow sprites: 0-5 segment colours, 6-7 lamp colours, 8 white */
function hex(h){return[parseInt(h.substr(1,2),16),parseInt(h.substr(3,2),16),parseInt(h.substr(5,2),16)]}
function sprite(h){
  var c=document.createElement('canvas');c.width=c.height=64;var g=c.getContext('2d'),r=hex(h),
      w=r.map(function(v){return round(v+(255-v)*.72)}),q=g.createRadialGradient(32,32,0,32,32,32),s='rgba('+r.join(',')+',';
  q.addColorStop(0,'rgba('+w.join(',')+',1)');q.addColorStop(.1,s+'.95)');q.addColorStop(.26,s+'.34)');
  q.addColorStop(.55,s+'.08)');q.addColorStop(1,s+'0)');g.fillStyle=q;g.fillRect(0,0,64,64);return c}
var SP=COL.map(sprite);SP.push(sprite('#ffb866'),sprite('#ffe1b3'),sprite('#ffffff'));

/* ---------- per-dot constants ---------- */
var F32=function(){return new Float32Array(N)},U8=function(){return new Uint8Array(N)};
var r1=F32(),ph=F32(),gj=F32(),rank=F32(),dl=F32(),bd=F32(),idx=new Uint16Array(N),
    hx=F32(),hy=F32(),hz=F32(),hc=U8(),bx=F32(),by=F32(),rx=F32(),ry=F32(),sx=F32(),sy=F32(),dom=U8(),
    asg=U8(),slot=new Uint16Array(N),
    tx=F32(),ty=F32(),ts=F32(),ta=F32(),tc=U8(),fx=F32(),fy=F32(),fs=F32(),fa=F32(),fc=U8(),qx=F32(),qy=F32(),qs=F32(),qa=F32(),qc=U8();
var cnt=[],cen=[],ZN=1.5,ZR=24,CAM=1.6;
(function(){
  var i,s,k,side,u,X,Y,q,e,z,row,j,m;
  for(s=0;s<NS;s++){cnt.push(0);cen.push([0,0,0])}
  for(i=0;i<N;i++){s=SEG[i];idx[i]=cnt[s]++;asg[i]=s;slot[i]=idx[i]}
  for(i=0;i<N;i++){
    s=SEG[i];cen[s][0]+=D.pc1[i]/cnt[s];cen[s][1]+=D.pc2[i]/cnt[s];cen[s][2]+=D.pc3[i]/cnt[s];
    r1[i]=rnd();ph[i]=rnd()*PI*2;gj[i]=gs();rank[i]=(idx[i]+rnd())/cnt[s];
    dl[i]=(s/5*.3+rnd()*.7);bd[i]=.12+.2*rnd();
    /* opening scene: a market aisle in perspective, stalls outlined in bulbs, strings of lights overhead */
    if(i%8===0){
      k=floor(rnd()*12);X=(round(rnd()*27)/27*2-1)*1.95;
      hx[i]=X;hy[i]=3+.55*(X/1.95)*(X/1.95);hz[i]=ZN+k*2+.55;hc[i]=7;
    }else{
      side=rnd()<.5?-1:1;k=floor(rnd()*16);u=rnd();q=rnd();e=rnd()<.5?0:1.1;z=ZN+k*1.5;hc[i]=6;
      if(u<.15){X=1.95;Y=2.35;z+=round(q*11)/11*1.1}
      else if(u<.27){X=1.95;Y=round(q*6)/6*2.35;z+=e}
      else if(u<.37){X=1.95+q*1.2;Y=2.35+q*.45;z+=e}
      else if(u<.45){X=3.15;Y=2.8;z+=q*1.1}
      else if(u<.57){X=1.95;Y=.95;z+=round(q*9)/9*1.1}
      else if(u<.86){X=2.02+q*1;Y=1+rnd()*.3;z+=rnd()*1.1;hc[i]=7}
      else{X=2.1+q*.9;Y=1.65+rnd()*.5;z+=rnd()*1.1}
      hx[i]=side*X;hy[i]=Y;hz[i]=z;
    }
    /* for the "53,130 splits" scene dot i stands for split i of the exported sample */
    row=B.cloud[i];m=0;for(j=1;j<NS;j++)if(row[j]>row[m])m=j;dom[i]=m;
  }
})();
var EFF_LO=1,EFF_HI=0;
(function(){var i,e;for(i=0;i<N;i++){e=B.cloud[i][NS];if(e<EFF_LO)EFF_LO=e;if(e>EFF_HI)EFF_HI=e}
  EFF_LO=floor(EFF_LO*10)/10;EFF_HI=max(EFF_HI,MARK[0].eff)+.035})();
var CAP=.52;PICK.forEach(function(p){p.shares.forEach(function(v){if(v+.02>CAP)CAP=v+.02})});
var YM=0;S.forEach(function(g){g.monthly_spend.forEach(function(v){if(v>YM)YM=v})});YM=Math.ceil(YM*1.08/50)*50;
var P_MIN=.0005,P_MAX=.8,P_LO=Math.log(P_MIN),P_HI=Math.log(P_MAX);

/* the budget scenes: which segment each dollar-dot belongs to. Dots that can stay, stay. */
function quota(sh){
  var t=0,q=[],rem=[],left=N,s;sh.forEach(function(v){t+=v});
  for(s=0;s<NS;s++){var x=sh[s]/t*N;q.push(floor(x));rem.push([x-floor(x),s]);left-=floor(x)}
  rem.sort(function(a,b){return b[0]-a[0]});for(s=0;s<left;s++)q[rem[s%NS][1]]++;return q}
function assign(sh){
  var need=quota(sh),have=[],pool=[],s,i;
  for(s=0;s<NS;s++)have.push([]);
  for(i=0;i<N;i++)have[asg[i]][slot[i]]=i;
  for(s=0;s<NS;s++)while(have[s].length>need[s])pool.push(have[s].pop());
  for(s=0;s<NS;s++)while(have[s].length<need[s])have[s].push(pool.pop());
  for(s=0;s<NS;s++)for(i=0;i<have[s].length;i++){asg[have[s][i]]=s;slot[have[s][i]]=i}
}
var cur=0;assign(PICK[0].shares);
var recAsg=new Uint8Array(asg),recSlot=new Uint16Array(slot);

/* ---------- geometry, recomputed on resize ---------- */
var NB=10,W=0,H=0,mob=false,dpr=1,G={},copies=[].slice.call(document.querySelectorAll('.copy'));
function barGeom(A){
  var head=mob?15:24,blk=A.h/NS,barH=blk-head-(mob?5:12),barW=A.w-(mob?0:12),need=CAP*N,
      r=max(1,floor(barH/Math.sqrt(barH*barW/need)));
  while(r*floor(barW*r/barH)<need)r++;
  return{A:A,head:head,blk:blk,r:r,d:barH/r,x0:A.x,x1:A.x+barW};
}
function layout(){
  W=window.innerWidth;H=window.innerHeight;mob=W<760;dpr=min(window.devicePixelRatio||1,2);
  cv.width=round(W*dpr);cv.height=round(H*dpr);cv.style.height=H+'px';
  var pad=H*.045,AR=[],i,A,s,top;
  for(i=0;i<NB;i++){
    if(mob){top=H-pad-copies[i].offsetHeight;AR.push({x:16,y:H*.085,w:W-32,h:max(min(top-H*.085-22,H*.6),H*.24),top:max(top,H*.3)})}
    else AR.push({x:W*.45,y:H*.13,w:W*.51,h:H*.75});
  }
  G.AR=AR;
  G.hero=[];for(i=0;i<NB;i++)G.hero.push(mob?{vx:W*.5,vy:AR[i].y+AR[i].h*.5,F:W*1.3}:{vx:W*.705,vy:H*.47,F:H*1.02});

  /* 1: the PCA cloud */
  A=AR[1];var sl=mob?16:23,R=min(A.w,A.h-sl*6-14)/2;
  G.cloud={cx:A.x+A.w*(mob?.55:.5),cy:A.y+A.h/2,k:R/(mob?4:3.5),R:R,slot:sl,A:A};

  /* 2: a column of households, a column of sales */
  A=AR[2];
  var b=mob?{lab:44,cw:92,rib:54,sw:30,head:24,foot:30,gap:2}:{lab:70,cw:150,rib:132,sw:54,head:34,foot:22,gap:3};
  b.x0=A.x+b.lab;b.x1=b.x0+b.cw;b.s0=b.x1+b.rib;b.s1=b.s0+b.sw;b.y0=A.y+b.head;b.h=A.h-b.head-b.foot;
  var av=b.h-(NS-1)*b.gap,ya=b.y0,yb=b.y0;b.hh=[];b.sl=[];
  for(s=0;s<NS;s++){
    var h1=S[s].household_share*av,h2=S[s].sales_share*av;
    b.hh.push([ya,ya+h1]);b.sl.push([yb,yb+h2]);ya+=h1+b.gap;yb+=h2+b.gap;
  }
  for(i=0;i<N;i++){
    s=SEG[i];var y=b.hh[s],hh=y[1]-y[0],cols=max(1,round(Math.sqrt(cnt[s]*b.cw/hh))),rows=Math.ceil(cnt[s]/cols),
        c=idx[i]%cols,r=floor(idx[i]/cols);
    bx[i]=b.x0+(c+.5+(r1[i]-.5)*.55)*b.cw/cols;by[i]=y[0]+(r+.5+(sin(ph[i])*.28))*hh/rows;
  }
  G.bars=b;

  /* 3: monthly spend lines */
  A=AR[3];
  G.chart=mob?{x0:A.x+30,x1:A.x+A.w-80,y0:A.y+26,y1:A.y+A.h-20,ym:YM}
             :{x0:A.x+50,x1:A.x+A.w-178,y0:A.y+40,y1:A.y+A.h-34,ym:YM};

  /* 4: one row per segment, left to right by predicted chance of not coming back (log scale) */
  A=AR[4];
  var rt={x0:A.x+(mob?2:8),x1:A.x+A.w-(mob?4:16),y0:A.y+(mob?4:10),y1:A.y+A.h-(mob?30:44)};rt.rh=(rt.y1-rt.y0)/NS;
  for(i=0;i<N;i++){
    var pl=min(max(1-D.p_return[i],P_MIN),P_MAX),g=max(-2.1,min(2.1,gj[i]));
    rx[i]=rt.x0+(Math.log(pl)-P_LO)/(P_HI-P_LO)*(rt.x1-rt.x0);ry[i]=rt.y0+(SEG[i]+.6)*rt.rh+g*rt.rh*.14;
  }
  G.ret=rt;

  /* 5: a histogram of splits by how well they do */
  A=AR[5];
  var sp={x0:A.x+(mob?4:14),x1:A.x+A.w-(mob?4:20),y1:A.y+A.h-(mob?30:46),top:A.y,A:A},roomH=(sp.y1-sp.top)*(mob?.56:.6),d,nb,cts,mx,bi,k;
  for(d=mob?5:8;d>1.6;d-=.2){
    nb=floor((sp.x1-sp.x0)/d);cts=new Uint16Array(nb);mx=0;
    for(i=0;i<N;i++){bi=min(nb-1,floor((B.cloud[i][NS]-EFF_LO)/(EFF_HI-EFF_LO)*nb));if(++cts[bi]>mx)mx=cts[bi]}
    if(mx*d<=roomH)break;
  }
  var bw=(sp.x1-sp.x0)/nb,order=[];for(i=0;i<N;i++)order.push(i);
  order.sort(function(p,q){return dom[p]-dom[q]||p-q});cts=new Uint16Array(nb);
  for(k=0;k<N;k++){i=order[k];bi=min(nb-1,floor((B.cloud[i][NS]-EFF_LO)/(EFF_HI-EFF_LO)*nb));
    sx[i]=sp.x0+(bi+.5)*bw;sy[i]=sp.y1-(cts[bi]+++.5)*d-2}
  sp.d=d;G.split=sp;

  /* 6 and 7: six bars made of dots */
  G.al=barGeom(AR[6]);G.si=barGeom(AR[7]);G.te=barGeom(AR[8]);
}

/* ---------- the arrangements: each writes a target position, size, alpha and colour for every dot ---------- */
var YAW0=-.62,TILT=.3,CD=15,yawNow=YAW0,yawT=0,beat=-1;
function L_hero(t){
  var h=G.hero[beat],sh=t*.38,i,z,p,k=mob?.085:.1;
  for(i=0;i<N;i++){
    z=hz[i]-sh;z=((z-ZN)%ZR+ZR)%ZR+ZN;p=h.F/z;
    tx[i]=h.vx+hx[i]*p;ty[i]=h.vy+(CAM-hy[i])*p;
    ts[i]=min(max(p*k,3),34)*(.8+.4*r1[i]);
    ta[i]=sm((z-ZN)/1.4)*sm((ZN+ZR-z)/5)*(.55+.45*r1[i])*(.82+.18*sin(t*1.4+ph[i]))*(beat?.6:1);
    tc[i]=hc[i];
  }
}
function prj(X,Y,Z,o){
  var c=G.cloud,ca=cos(yawNow),sa=sin(yawNow),ct=cos(TILT),st=sin(TILT),
      x1=X*ca+Z*sa,z1=-X*sa+Z*ca,y1=Y*ct-z1*st,z2=Y*st+z1*ct,f=CD/(CD-z2);
  o.x=c.cx+x1*c.k*f;o.y=c.cy-y1*c.k*f;o.z=z2;o.f=f;return o}
function L_cloud(t){
  yawNow=YAW0+(t-yawT)*.075;
  var c=G.cloud,ca=cos(yawNow),sa=sin(yawNow),ct=cos(TILT),st=sin(TILT),base=mob?5.6:8.6,i,X,Y,Z,x1,z1,y1,z2,f;
  for(i=0;i<N;i++){
    X=D.pc1[i];Y=D.pc2[i];Z=D.pc3[i];
    x1=X*ca+Z*sa;z1=-X*sa+Z*ca;y1=Y*ct-z1*st;z2=Y*st+z1*ct;f=CD/(CD-z2);
    tx[i]=c.cx+x1*c.k*f;ty[i]=c.cy-y1*c.k*f;
    ts[i]=base*f*f*(.85+.3*r1[i]);ta[i]=.42+.5*sm((z2+3.5)/7);tc[i]=SEG[i];
  }
}
function L_bars(){
  var z=mob?4.8:7.4,i;
  for(i=0;i<N;i++){tx[i]=bx[i];ty[i]=by[i];ts[i]=z*(.85+.3*r1[i]);ta[i]=.9;tc[i]=SEG[i]}
}
function L_lines(t){
  var c=G.chart,pw=(c.x1-c.x0)/11,ky=(c.y1-c.y0)/c.ym,i,s,u,m,j,ms,dy,ln,jt,hot,ed;
  for(i=0;i<N;i++){
    s=SEG[i];hot=s===2;u=rank[i];
    if(hot)u=(u+t*.011)%1;
    m=u*11;j=min(10,floor(m));ms=S[s].monthly_spend;dy=-(ms[j+1]-ms[j])*ky;ln=Math.sqrt(pw*pw+dy*dy);
    jt=gj[i]*(hot?(mob?3.6:5.6):(mob?1.6:2.2));
    tx[i]=c.x0+m*pw-dy/ln*jt;ty[i]=c.y1-(ms[j]+(ms[j+1]-ms[j])*(m-j))*ky+pw/ln*jt;
    if(hot){ed=sm(u/.03)*sm((1-u)/.03);ts[i]=(mob?9:12.5)*(.8+.5*r1[i]);ta[i]=.92*ed}
    else{ts[i]=mob?3.8:5;ta[i]=.2+.12*r1[i]}
    tc[i]=s;
  }
}
function L_ret(t){
  var i,gone;
  for(i=0;i<N;i++){
    gone=!D.returned[i];tx[i]=rx[i];ty[i]=ry[i];
    if(gone){ts[i]=(mob?10:15)*(.9+.12*sin(t*2+ph[i]));ta[i]=1;tc[i]=8}
    else{ts[i]=mob?4:5.6;ta[i]=.5;tc[i]=SEG[i]}
  }
}
function L_split(){
  var z=G.split.d*2.5,i;
  for(i=0;i<N;i++){tx[i]=sx[i];ty[i]=sy[i];ts[i]=z;ta[i]=.85;tc[i]=dom[i]}
}
function barXY(g,s,k,i){tx[i]=g.x0+(floor(k/g.r)+.5)*g.d;ty[i]=g.A.y+s*g.blk+g.head+(k%g.r+.5)*g.d}
function L_alloc(){
  var g=G.al,z=g.d*2.3,i;
  for(i=0;i<N;i++){barXY(g,asg[i],slot[i],i);ts[i]=z;ta[i]=.9;tc[i]=asg[i]}
}
function L_sim(){
  var g=G.si,z=g.d*2.3,i;
  for(i=0;i<N;i++){barXY(g,recAsg[i],recSlot[i],i);ts[i]=z;ta[i]=.9;tc[i]=recAsg[i]}
}
function L_test(t){
  var g=G.te,z=g.d*2.3,i,held;
  for(i=0;i<N;i++){
    held=r1[i]<SET.control_share;barXY(g,SEG[i],idx[i],i);
    ts[i]=held?z*1.5:z;ta[i]=held?1:.5;tc[i]=held?8:SEG[i];
  }
}
var LAY=[L_hero,L_cloud,L_bars,L_lines,L_ret,L_split,L_alloc,L_sim,L_test,L_hero];

/* ---------- canvas text ---------- */
function txt(s,x,y,o){
  ctx.font=(o.w||400)+' '+o.px+'px '+MONO;ctx.textAlign=o.al||'left';ctx.textBaseline='middle';
  if('letterSpacing' in ctx)ctx.letterSpacing=(o.ls||0)+'px';
  ctx.globalAlpha=o.a==null?1:o.a;
  if(o.halo){ctx.lineJoin='round';ctx.lineWidth=o.halo;ctx.strokeStyle=BG;ctx.strokeText(s,x,y)}
  ctx.fillStyle=o.c||INK;ctx.fillText(s,x,y);
}
function tw(s,o){ctx.font=(o.w||400)+' '+o.px+'px '+MONO;if('letterSpacing' in ctx)ctx.letterSpacing=(o.ls||0)+'px';return ctx.measureText(s).width}
function line(x0,y0,x1,y1,c,a,w,dash){
  ctx.globalAlpha=a;ctx.strokeStyle=c;ctx.lineWidth=w||1;ctx.setLineDash(dash||[]);
  ctx.beginPath();ctx.moveTo(x0,y0);ctx.lineTo(x1,y1);ctx.stroke();ctx.setLineDash([]);
}

/* ---------- what each scene draws around its dots. pass 0 is under the dots, pass 1 on top ---------- */
var P={};
function O_hero(a,pass,b){
  if(pass)return;var h=G.hero[b],z=mob?W*.8:H*.62,g=ctx.createRadialGradient(h.vx,h.vy,0,h.vx,h.vy,z);
  g.addColorStop(0,'rgba(255,170,90,.42)');g.addColorStop(.14,'rgba(255,140,70,.2)');g.addColorStop(.4,'rgba(255,120,60,.07)');g.addColorStop(1,'rgba(255,110,60,0)');
  ctx.globalAlpha=a*(b?.6:1);ctx.fillStyle=g;ctx.fillRect(h.vx-z,h.vy-z,z*2,z*2);
}
var SLOT=[[1,3,4],[2,5,0]];
function O_cloud(a,pass){
  var c=G.cloud,A=c.A,px=mob?9.5:11,ls=mob?.6:1.1,g,j,s,lx,ly,nm,w,hw,FY=-2.6,RR=3.1,x0,y0;
  if(!pass){
    /* a faint turntable under the cloud so the turning reads as depth */
    ctx.strokeStyle=INK;ctx.lineWidth=1;
    for(g=1;g<=2;g++){ctx.globalAlpha=.1*g*a;ctx.beginPath();
      for(j=0;j<=60;j++){prj(RR*g/2*cos(j/30*PI),FY,RR*g/2*sin(j/30*PI),P);ctx[j?'lineTo':'moveTo'](P.x,P.y)}ctx.stroke()}
    for(j=0;j<24;j++){prj(RR*cos(j/12*PI),FY,RR*sin(j/12*PI),P);x0=P.x;y0=P.y;prj((RR+.18)*cos(j/12*PI),FY,(RR+.18)*sin(j/12*PI),P);line(x0,y0,P.x,P.y,INK,.3*a,1)}
    prj(0,FY,0,P);x0=P.x;y0=P.y;prj(0,3,0,P);line(x0,y0,P.x,P.y,INK,.1*a,1,[2,5]);
    txt('PC2',P.x,P.y-9,{px:mob?7.5:9,a:.5*a,c:DIM,al:'center',ls:1});
    prj(RR+.6,FY,0,P);txt('PC1',P.x,P.y,{px:mob?7.5:9,a:.5*a,c:DIM,al:'center',ls:1});
    prj(0,FY,RR+.6,P);txt('PC3',P.x,P.y,{px:mob?7.5:9,a:.5*a,c:DIM,al:'center',ls:1});
  }
  for(g=0;g<2;g++)for(j=0;j<3;j++){
    s=SLOT[g][j];prj(cen[s][0],cen[s][1],cen[s][2],P);
    ly=g?c.cy+c.R+c.slot*(j+.7):c.cy-c.R-c.slot*(2.7-j)+c.slot*.3;
    nm=S[s].name.toUpperCase();
    w=tw(nm+'   '+S[s].households,{px:px,w:500,ls:ls});hw=w/2+4;
    lx=c.cx+(P.x-c.cx)*1.9;lx=min(max(lx,A.x+hw),A.x+A.w-hw);
    if(!pass){
      line(lx,ly+(g?-8:8),P.x,P.y,COL[s],.5*a,1);
      ctx.globalAlpha=.9*a;ctx.fillStyle=BG;ctx.beginPath();ctx.arc(P.x,P.y,4.5,0,7);ctx.fill();
      ctx.strokeStyle=COL[s];ctx.lineWidth=1.3;ctx.stroke();
    }else{
      txt(nm,lx-w/2,ly,{px:px,w:500,ls:ls,a:a,c:INK,halo:4});
      txt(''+S[s].households,lx+w/2,ly,{px:px,w:700,ls:ls,a:a,c:COL[s],al:'right',halo:4});
    }
  }
}
function O_bars(a,pass){
  var b=G.bars,s,px=mob?8.6:10.5,ls=mob?0:.6,ya,yb,g,i;
  if(!pass){
    ctx.globalCompositeOperation='lighter';
    for(s=0;s<NS;s++){
      ya=b.hh[s];yb=b.sl[s];var top=s<2,x0=b.x1+6,x1=b.s0-4,mx=(x0+x1)/2;
      g=ctx.createLinearGradient(x0,0,x1,0);g.addColorStop(0,COL[s]+'10');g.addColorStop(1,COL[s]+(top?'70':'4a'));
      ctx.globalAlpha=a;ctx.fillStyle=g;ctx.beginPath();ctx.moveTo(x0,ya[0]);ctx.bezierCurveTo(mx,ya[0],mx,yb[0],x1,yb[0]);
      ctx.lineTo(x1,yb[1]);ctx.bezierCurveTo(mx,yb[1],mx,ya[1],x0,ya[1]);ctx.closePath();ctx.fill();
    }
    ctx.globalCompositeOperation='source-over';
    for(s=0;s<NS;s++){
      yb=b.sl[s];g=ctx.createLinearGradient(b.s0,0,b.s1,0);g.addColorStop(0,COL[s]+'8c');g.addColorStop(1,COL[s]+'e0');
      ctx.shadowColor=COL[s]+'99';ctx.shadowBlur=mob?10:16;ctx.globalAlpha=a;ctx.fillStyle=g;
      ctx.fillRect(b.s0,yb[0],b.sw,max(yb[1]-yb[0],1.5));ctx.shadowBlur=0;
    }
    return;
  }
  txt('HOUSEHOLDS',(b.x0+b.x1)/2,b.y0-(mob?13:18),{px:px,w:500,a:.9*a,c:AMB,al:'center',ls:mob?1:2});
  txt('SALES',(b.s0+b.s1)/2,b.y0-(mob?13:18),{px:px,w:500,a:.9*a,c:AMB,al:'center',ls:mob?1:2});
  var lh=mob?25:31,L=[],hi;
  for(s=0;s<NS;s++){
    ya=b.hh[s];hi=s<2||s===5;
    txt(pct(S[s].household_share),b.x0-(mob?7:12),(ya[0]+ya[1])/2,{px:mob?9.5:12,w:hi?700:400,a:(hi?1:.7)*a,c:hi?INK:DIM,al:'right'});
    L.push({s:s,y0:(b.sl[s][0]+b.sl[s][1])/2});
  }
  L[0].y=L[0].y0;for(i=1;i<NS;i++)L[i].y=max(L[i].y0,L[i-1].y+lh);
  for(i=0;i<NS;i++){
    s=L[i].s;hi=s<2||s===5;var x=b.s1+(mob?9:18),d=mob?5.5:7;
    if(abs(L[i].y-L[i].y0)>3)line(b.s1+2,L[i].y0,x-3,L[i].y-d+1,COL[s],.6*a,1);
    txt(S[s].name.toUpperCase(),x,L[i].y-d,{px:px,w:hi?500:400,a:(hi?1:.72)*a,c:hi?INK:'#cdbfb3',ls:ls});
    txt(pct(S[s].sales_share),x,L[i].y+d,{px:mob?9.5:12,w:700,a:a,c:COL[s]});
    txt('OF SALES',x+(mob?40:52),L[i].y+d,{px:mob?7.8:9.5,a:.7*a,c:DIM,ls:ls});
  }
}
function O_lines(a,pass){
  var c=G.chart,pw=(c.x1-c.x0)/11,ky=(c.y1-c.y0)/c.ym,px=mob?8.5:10.5,s,m,v,ms,hx0=c.x0+8.5*pw,
      X=function(m){return c.x0+m*pw},Y=function(v){return c.y1-v*ky};
  if(!pass){
    ctx.globalAlpha=a;ctx.fillStyle='rgba(255,226,190,.04)';ctx.fillRect(hx0,c.y0,c.x1-hx0,c.y1-c.y0);
    for(v=0;v<c.ym;v+=100){
      line(c.x0,Y(v),c.x1,Y(v),INK,(v?.11:.34)*a,1);
      txt('$'+v,c.x0-8,Y(v),{px:px,a:.78*a,c:DIM,al:'right'});
    }
    for(m=0;m<12;m++)txt(MO[m].toUpperCase(),X(m),c.y1+(mob?12:17),{px:mob?7.8:px,a:(m===0||m===8?1:.72)*a,c:m===0||m===8?INK:DIM,al:'center',ls:mob?0:.6});
    line(hx0,c.y0-4,hx0,c.y1,AMB,.7*a,1,[3,4]);
    for(s=0;s<NS;s++){
      if(s===2)continue;ms=S[s].monthly_spend;ctx.globalAlpha=.34*a;ctx.strokeStyle=COL[s];ctx.lineWidth=1;ctx.beginPath();
      for(m=0;m<12;m++)ctx[m?'lineTo':'moveTo'](X(m),Y(ms[m]));ctx.stroke();
    }
    ms=S[2].monthly_spend;ctx.globalCompositeOperation='lighter';ctx.lineJoin='round';ctx.lineCap='round';
    ctx.beginPath();for(m=0;m<12;m++)ctx[m?'lineTo':'moveTo'](X(m),Y(ms[m]));
    ctx.strokeStyle=COL[2];ctx.globalAlpha=.16*a;ctx.lineWidth=mob?9:13;ctx.stroke();
    ctx.globalAlpha=.9*a;ctx.lineWidth=mob?1.6:2.2;ctx.strokeStyle='#ff8a66';ctx.stroke();
    ctx.globalCompositeOperation='source-over';
    return;
  }
  txt('AVERAGE SPEND PER HOUSEHOLD, PER MONTH',c.x0-(mob?26:36),c.y0-(mob?15:22),{px:mob?7.8:px,a:.8*a,c:DIM,ls:mob?.3:1});
  txt('OCT TO DEC: NOT USED FOR THE SEGMENTS',hx0+6,c.y0+(mob?5:7),{px:mob?6.6:px-1.5,a:a,c:AMB,ls:mob?0:.6,halo:3});
  /* line names in the right margin, nudged apart where two lines end close together */
  var lh=mob?21:17,L=[],i,parts;
  for(s=0;s<NS;s++)L.push({s:s,y0:Y(S[s].monthly_spend[11])});
  L.sort(function(p,q){return p.y0-q.y0});
  L[0].y=L[0].y0-(mob?4:2);for(i=1;i<L.length;i++)L[i].y=max(L[i].y0,L[i-1].y+lh);
  for(i=0;i<L.length;i++){
    s=L[i].s;var hot=s===2,o={px:mob?8.4:px,w:hot?700:400,a:(hot?1:.74)*a,c:hot?HOT:'#cdbfb3',ls:mob?0:.5};
    line(c.x1+3,L[i].y0,c.x1+(mob?8:13),L[i].y,COL[s],(hot?.9:.5)*a,1);
    if(mob){
      parts=S[s].name.split(' ');var k=parts.length>2?2:1,l1=parts.slice(0,k).join(' '),l2=parts.slice(k).join(' ');
      txt(l1.toUpperCase(),c.x1+11,L[i].y-(l2?4.6:0),o);if(l2)txt(l2.toUpperCase(),c.x1+11,L[i].y+4.6,o);
    }else txt(S[s].name.toUpperCase(),c.x1+18,L[i].y,o);
  }
  /* the two numbers from the text, read off the data */
  ms=S[2].monthly_spend;
  var cp=mob?11:14,q=[[0,ms[0]],[8,ms[8]]];
  for(i=0;i<2;i++){
    var x=X(q[i][0]),y=Y(q[i][1]);
    ctx.globalAlpha=a;ctx.fillStyle=BG;ctx.strokeStyle='#ffd9c9';ctx.lineWidth=1.5;ctx.beginPath();ctx.arc(x,y,mob?3.5:4.5,0,7);ctx.fill();ctx.stroke();
    line(x,y+7,x,y+(mob?17:24),'#ffd9c9',.6*a,1);
    txt(usd(q[i][1]),x+(i?0:-3),y+(mob?26:35),{px:cp,w:700,a:a,c:'#ffe3d6',al:i?'center':'left',halo:4});
    txt(MO[q[i][0]].toUpperCase(),x+(i?0:-3),y+(mob?38:51),{px:mob?7.8:px,a:.9*a,c:HOT,al:i?'center':'left',ls:1,halo:4});
  }
}
var RTICK=[.001,.002,.005,.01,.02,.05,.1,.2,.5];
function O_ret(a,pass){
  var r=G.ret,px=mob?8.2:10.5,ls=mob?0:.6,s,i,x,y,w,o,
      X=function(p){return r.x0+(Math.log(p)-P_LO)/(P_HI-P_LO)*(r.x1-r.x0)};
  if(!pass){
    for(i=0;i<RTICK.length;i++){
      x=X(RTICK[i]);line(x,r.y0,x,r.y1,INK,.09*a,1);
      txt((RTICK[i]*100)+'%',x,r.y1+(mob?10:14),{px:mob?7.8:px,a:.8*a,c:DIM,al:'center'});
    }
    for(s=1;s<NS;s++)line(r.x0,r.y0+s*r.rh,r.x1,r.y0+s*r.rh,INK,.12*a,1,[2,5]);
    line(r.x0,r.y1,r.x1,r.y1,INK,.34*a,1);
    return;
  }
  txt('PREDICTED CHANCE OF NOT COMING BACK  →',r.x1,r.y1+(mob?23:33),{px:mob?7.6:px,a:.85*a,c:AMB,al:'right',ls:ls});
  if(!mob)txt('←  SAFER',r.x0,r.y1+33,{px:px,a:.7*a,c:DIM,ls:ls});
  for(s=0;s<NS;s++){
    y=r.y0+s*r.rh+(mob?9:13);o={px:px,w:500,a:a,c:INK,ls:ls,halo:4};
    txt(S[s].name.toUpperCase(),r.x0+2,y,o);w=tw(S[s].name.toUpperCase(),o);
    txt(S[s].not_returned+' OF '+S[s].households+' LEFT',r.x0+2+w+(mob?7:12),y,{px:mob?7.6:px,w:500,a:.95*a,c:COL[s],ls:ls,halo:4});
  }
}
function O_split(a,pass){
  var sp=G.split,px=mob?7.8:10.5,ls=mob?0:.6,v,i,x,y,m,o,w,pw,left,
      X=function(e){return sp.x0+(e-EFF_LO)/(EFF_HI-EFF_LO)*(sp.x1-sp.x0)};
  if(!pass){
    line(sp.x0,sp.y1,sp.x1,sp.y1,INK,.34*a,1);
    for(v=Math.ceil(EFF_LO*10)/10;v<EFF_HI-.001;v+=.1){x=X(v);line(x,sp.y1,x,sp.y1+4,INK,.4*a,1);
      txt(round(v*100)+'%',x,sp.y1+(mob?11:15),{px:mob?7.8:px,a:.8*a,c:DIM,al:'center'})}
    for(i=0;i<MARK.length;i++){m=MARK[i];x=X(m.eff);y=sp.top+(mob?8:12)+i*(mob?19:31);
      line(x,y+(mob?7:10),x,sp.y1,m.hot?AMB:INK,(m.hot?.85:.4)*a,1,m.hot?[]:[2,4])}
    return;
  }
  txt('SHARE OF THE BEST POSSIBLE RESULT, AVERAGED OVER '+V.n_draws+' SCENARIOS  →',sp.x1,sp.y1+(mob?24:35),{px:mob?6.4:px,a:.85*a,c:AMB,al:'right',ls:ls});
  if(!mob)txt('COLOUR: THE SEGMENT THAT GETS THE MOST',sp.x0,sp.top+12,{px:px-1,a:.6*a,c:DIM,ls:ls});
  for(i=0;i<MARK.length;i++){
    m=MARK[i];x=X(m.eff);y=sp.top+(mob?8:12)+i*(mob?19:31);
    o={px:mob?7.6:px,w:m.hot?700:500,a:a,c:m.hot?AMB:INK,ls:ls,halo:4};
    var nm=m.label.toUpperCase(),pc=pct(m.eff,0);w=tw(nm,o);pw=tw(pc,{px:o.px+2,w:700});
    left=x-10-w-pw-8>sp.A.x-(mob?0:40);
    if(left){txt(pc,x-8,y,{px:o.px+2,w:700,a:a,c:m.hot?AMB:'#fff6ea',al:'right',halo:4});txt(nm,x-8-pw-8,y,{px:o.px,w:o.w,a:a,c:o.c,ls:ls,al:'right',halo:4})}
    else{txt(pc,x+8,y,{px:o.px+2,w:700,a:a,c:'#fff6ea',halo:4});txt(nm,x+8+pw+8,y,o)}
    ctx.globalAlpha=a;ctx.fillStyle=m.hot?AMB:INK;ctx.beginPath();ctx.arc(x,y,m.hot?3.2:2.2,0,7);ctx.fill();
  }
}
function barLabels(g,a,right){
  var px=mob?8.2:10.5,ls=mob?0:.6,s,y,r,w;
  for(s=0;s<NS;s++){
    y=g.A.y+s*g.blk+g.head/2-1;r=right(s);
    txt(S[s].name.toUpperCase(),g.x0,y,{px:px,w:500,a:a,c:INK,ls:ls});
    txt(r[0],g.x1,y,{px:mob?9.5:12,w:700,a:a,c:COL[s],al:'right'});
    if(r[1]){w=tw(r[0],{px:mob?9.5:12,w:700});txt(r[1],g.x1-w-(mob?6:10),y,{px:mob?7.4:px-1,a:.75*a,c:DIM,al:'right',ls:ls})}
  }
}
function O_alloc(a,pass){
  if(!pass)return;var p=PICK[cur];
  barLabels(G.al,a,function(s){
    return[usdk(p.shares[s]*SET.budget),cur?pct(p.shares[s],0)+' OF THE BUDGET':usd2(REC[s].dollars_per_treated)+(mob?' EACH':' PER HOUSEHOLD')]});
}
function O_sim(a,pass){
  var g=G.si,q=quota(simOut.best.map(function(v){return v+1e-9})),s,x,y0;
  if(!pass)return;
  barLabels(g,a,function(s){return['+'+money(simOut.gain[s]),mob?'SALES':'EXTRA SALES']});
  /* amber marks: where each bar would end in the best split for this exact scenario */
  for(s=0;s<NS;s++){
    x=min(g.x0+Math.ceil(q[s]/g.r)*g.d+1,g.A.x+g.A.w);y0=g.A.y+s*g.blk+g.head;
    line(x,y0-3,x,y0+g.r*g.d+3,AMB,.95*a,mob?1.5:2);
    txt(pct(simOut.best[s],0),x+5,y0+g.r*g.d-(mob?3:5),{px:mob?7.6:10,w:700,a:a,c:AMB,halo:4});
  }
}
function O_test(a,pass){
  if(!pass)return;
  barLabels(G.te,a,function(s){return[fmt(TEST[s].control)+' HELD OUT',mob?'':fmt(TEST[s].treated)+' CONTACTED']});
}
var OV=[O_hero,O_cloud,O_bars,O_lines,O_ret,O_split,O_alloc,O_sim,O_test,O_hero],ov=[];
(function(){for(var i=0;i<NB;i++)ov.push(0)})();

/* ---------- transitions ---------- */
var hov=-1,dir=1,trans=false,tStart=0,DUR=0,STAG=0,T0=performance.now(),last=T0,queued=false,VEIL=document.querySelector('.veil'),
    tk=document.getElementById('tk');
(function(){for(var i=0;i<NB;i++)tk.appendChild(document.createElement('i'))})();
function retarget(now,dur,stag){
  for(var i=0;i<N;i++){fx[i]=qx[i];fy[i]=qy[i];fs[i]=qs[i];fa[i]=qa[i];fc[i]=qc[i]}
  trans=!RM;tStart=now;DUR=RM?0:dur;STAG=RM?0:stag;
}
function setBeat(b,now){
  if(b===beat)return;
  var i,first=beat<0;now=now||performance.now();
  dir=b>beat?1:-1;beat=b;hideTip();
  if(first){LAY[b](0);for(i=0;i<N;i++){qx[i]=tx[i];qy[i]=ty[i];qs[i]=ts[i]*.4;qa[i]=0;qc[i]=tc[i]}}
  retarget(now,2100,850);
  if(b===1)yawT=RM?0:(now-T0)/1000;
  [].forEach.call(tk.children,function(n,j){n.classList.toggle('on',j===b)});
  document.getElementById('bar').classList.toggle('on',b>0);veil();
  if(RM)kick();
}
function frame(now){
  queued=false;
  var t=RM?0:(now-T0)/1000,dt=min(now-last,100),el=now-tStart,i,b,x,y,s,a,e,p,dx,dy,k,c,c2;last=now;
  if(beat<0)return;
  LAY[beat](t);
  if(trans&&el>DUR+STAG)trans=false;
  for(b=0;b<NB;b++){
    var on=b===beat&&(!trans||el>DUR*.62+STAG*.4||DUR<2000||(b===0&&el>300));
    ov[b]=RM?(on?1:0):ov[b]+((on?1:0)-ov[b])*(1-Math.exp(-dt/(on?420:150)));
  }
  ctx.setTransform(dpr,0,0,dpr,0,0);ctx.globalCompositeOperation='source-over';ctx.globalAlpha=1;ctx.clearRect(0,0,W,H);
  for(b=0;b<NB;b++)if(ov[b]>.01)OV[b](ov[b],0,b);
  ctx.globalCompositeOperation='lighter';
  var wob=RM||beat>=5&&beat<=8?0:(mob?.7:1.1);
  for(i=0;i<N;i++){
    x=tx[i]+sin(t*.55+ph[i])*wob;y=ty[i]+cos(t*.47+ph[i]*1.7)*wob;s=ts[i];a=ta[i];c=tc[i];c2=-1;e=1;
    if(trans){
      p=(el-dl[i]*STAG)/DUR;
      e=p<=0?0:p>=1?1:p<.5?8*p*p*p*p:1-Math.pow(-2*p+2,4)/2;
      if(e<1){
        dx=x-fx[i];dy=y-fy[i];k=sin(PI*e)*bd[i]*dir;
        x=fx[i]+dx*e-dy*k;y=fy[i]+dy*e+dx*k;s=fs[i]+(s-fs[i])*e+sin(PI*e)*1.2;a=fa[i]+(a-fa[i])*e;
        if(fc[i]!==c)c2=fc[i];
      }
    }
    qx[i]=x;qy[i]=y;qs[i]=s;qa[i]=a;qc[i]=c2>=0&&e<.5?c2:c;
    if(a<.012||x<-s||y<-s||x>W+s||y>H+s)continue;
    if(c2>=0){
      ctx.globalAlpha=min(1,a*(1-e));ctx.drawImage(SP[c2],x-s/2,y-s/2,s,s);
      ctx.globalAlpha=min(1,a*e);ctx.drawImage(SP[c],x-s/2,y-s/2,s,s);
    }else{ctx.globalAlpha=a>1?1:a;ctx.drawImage(SP[c],x-s/2,y-s/2,s,s)}
  }
  ctx.globalCompositeOperation='source-over';
  for(b=1;b<NB;b++)if(ov[b]>.01)OV[b](ov[b],1,b);
  if(hov>=0&&!trans){ctx.globalAlpha=1;ctx.strokeStyle='#fff';ctx.lineWidth=1.5;ctx.beginPath();ctx.arc(qx[hov],qy[hov],max(6,qs[hov]*.42),0,7);ctx.stroke()}
  ctx.globalAlpha=1;
  if(!RM)kick();
}
function veil(){if(mob&&beat>=0)VEIL.style.setProperty('--v',(G.AR[beat].top/H*100-4).toFixed(1)+'%')}
function kick(){if(!queued){queued=true;requestAnimationFrame(frame)}}

/* ---------- scroll: the text nearest its resting place decides the scene; text fades as it leaves ---------- */
var tick=false;
function measure(){
  tick=false;var best=0,bdist=1e9,pad=mob?H*.045:0;
  copies.forEach(function(c,i){
    var r=c.getBoundingClientRect(),o,d;
    if(mob){d=(H-pad)-r.bottom;o=d>0?1-sm((d-H*.03)/(H*.2)):sm((H-r.top)/(H*.22))}
    else{d=r.top+r.height/2-H/2;o=1-sm((abs(d)-H*.2)/(H*.3))}
    if(abs(d)<bdist){bdist=abs(d);best=i}
    c.style.opacity=o.toFixed(3);c.style.visibility=o<.02?'hidden':'visible';
  });
  setBeat(best);
}
function onScroll(){hideTip();if(!tick){tick=true;requestAnimationFrame(measure)}}

/* ---------- the strategy picker ---------- */
var pickEl=document.getElementById('pick'),scoreEl=document.getElementById('score');
function choose(i,quiet){
  cur=i;
  [].forEach.call(pickEl.children,function(n,j){n.setAttribute('aria-pressed',String(j===i))});
  scoreEl.innerHTML='<b>'+pct(PICK[i].eff,0)+'</b> of the best possible result, on average'+
    (i?'. The recommended split gets '+pct(PICK[0].eff,0)+'.':'. Nothing I tried does better.');
  assign(PICK[i].shares);
  if(!quiet&&beat===6){retarget(performance.now(),1100,350);kick()}
}
PICK.forEach(function(p,i){
  var b=document.createElement('button');b.type='button';b.textContent=p.label;
  b.addEventListener('click',function(){choose(i)});pickEl.appendChild(b);
});
choose(0,true);

/* ---------- the simulator: three sliders, one scenario ---------- */
var simEl=document.getElementById('sim'),outEl=document.getElementById('out'),noteEl=document.getElementById('simnote');
function simShow(){
  simRun();
  var m=simOut.sales*SIM.margin,ok=simOut.net>=0;
  outEl.innerHTML='<div><span>Extra sales in a year</span><u></u><b>'+money(simOut.sales)+'</b></div>'+
    '<div><span>Margin earned on them</span><u></u><b>'+money(m)+'</b></div>'+
    '<div class="tot '+(ok?'pos':'neg')+'"><span>After the '+V.budget+' spent</span><u></u><b>'+(ok?'+':'')+money(simOut.net)+'</b></div>';
  noteEl.innerHTML='In this case the recommended split earns <b>'+pct(simOut.ratio,0)+'</b> of what the best split would. The amber marks show that best split.';
  kick();
}
[['kappa','Dollars per household it takes to change behaviour',function(v){return usd2(v)},true],
 ['delta','Share of the at-risk sales marketing can save',function(v){return pct(v,0)}],
 ['gamma','Share of the room to grow it can capture',function(v){return pct(v,0)}]
].forEach(function(c){
  var k=c[0],lo=RNG[k].low,hi=RNG[k].high,log=c[3],
      toV=function(t){return log?lo*Math.pow(hi/lo,t):lo+(hi-lo)*t},
      toT=function(v){return log?Math.log(v/lo)/Math.log(hi/lo):(v-lo)/(hi-lo)},
      lab=document.createElement('label'),inp=document.createElement('input'),val=document.createElement('output'),nm=document.createElement('span');
  nm.textContent=c[1];val.textContent=c[2](SIM[k]);
  inp.type='range';inp.min=0;inp.max=1;inp.step=.005;inp.value=toT(SIM[k]);
  inp.setAttribute('aria-valuetext',c[2](SIM[k]));
  inp.addEventListener('input',function(){SIM[k]=toV(+inp.value);val.textContent=c[2](SIM[k]);inp.setAttribute('aria-valuetext',val.textContent);simShow()});
  lab.appendChild(nm);lab.appendChild(val);lab.appendChild(inp);simEl.appendChild(lab);
});
simShow();

/* ---------- hover (or tap) a dot to see what it stands for ---------- */
var tip=document.createElement('div');tip.className='tip';tip.setAttribute('role','status');document.body.appendChild(tip);
var TIPS={1:1,2:1,3:1,4:1,5:2,8:1};
function hideTip(){if(hov>=0||tip.style.display==='block'){hov=-1;tip.style.display='none';kick()}}
function tipHTML(i){
  var s,h,row;
  if(TIPS[beat]===2){
    row=B.cloud[i];h='<b>One way to split the '+V.budget+'</b>';
    for(s=0;s<NS;s++)h+='<div><i style="--c:'+COL[s]+'"></i><span>'+S[s].name+'</span><em>'+pct(row[s],0)+'</em></div>';
    return h+'<p>Earns '+pct(row[NS],0)+' of the best possible result</p>';
  }
  s=SEG[i];
  return '<b><i style="--c:'+COL[s]+'"></i>'+S[s].name+'</b>'+
    '<div><span>Spent, Jan to Sep</span><em>'+usd(D.spend[i])+'</em></div>'+
    '<div><span>Trips</span><em>'+D.trips[i]+'</em></div>'+
    '<div><span>Predicted to return</span><em>'+pct(D.p_return[i],1)+'</em></div>'+
    '<div><span>Oct to Dec</span><em>'+(D.returned[i]?'spent '+usd(D.holdout_spend[i]):'did not come back')+'</em></div>';
}
function point(e){
  if(!TIPS[beat]||trans||(e.target.closest&&e.target.closest('.copy,.bar'))){hideTip();return}
  var x=e.clientX,y=e.clientY,R=e.pointerType==='touch'?22:13,best=-1,bd2=R*R,i,dx,dy,d2;
  for(i=0;i<N;i++){if(qa[i]<.15)continue;dx=qx[i]-x;dy=qy[i]-y;d2=dx*dx+dy*dy;if(d2<bd2){bd2=d2;best=i}}
  if(best<0){hideTip();return}
  if(best!==hov){hov=best;tip.innerHTML=tipHTML(best)}
  tip.style.display='block';
  var w=tip.offsetWidth,h=tip.offsetHeight,tx0=x+16,ty0=y+16;
  if(tx0+w>W-8)tx0=x-16-w;if(tx0<8)tx0=8;if(ty0+h>H-8)ty0=y-16-h;if(ty0<8)ty0=8;
  tip.style.transform='translate('+round(tx0)+'px,'+round(ty0)+'px)';kick();
}
window.addEventListener('pointermove',function(e){if(e.pointerType!=='touch')point(e)});
window.addEventListener('pointerdown',function(e){if(e.pointerType==='touch')point(e)});

function relayout(){layout();veil();measure();kick()}
layout();measure();kick();
window.addEventListener('scroll',onScroll,{passive:true});
window.addEventListener('resize',relayout);
if(document.fonts&&document.fonts.ready)document.fonts.ready.then(relayout);
}
})();
