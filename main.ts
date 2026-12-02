import f from"node:fs";
const VE="#VALUE!",DE="#DIV/0!",RE="#REF!",NE="#N/A",UE="#NUM!",ME="#NAME?",CE="#CIRC!",TR="TRUE",FA="FALSE";
const E=c=>({e:c}),I=v=>v&&v.e;
const PN=s=>{let m=/^\s*([+-]?(?:\d+(?:\.\d*)?|\.\d+)(?:[eE][+-]?\d+)?)\s*(%?)\s*$/.exec(s);return m?+m[1]*(m[2]?.01:1):null};
const N=v=>I(v)?v:v==null?0:typeof v=="string"?PN(v)??E(VE):+v;
const T=v=>I(v)?v:v==null?"":typeof v=="number"?""+(+v.toPrecision(15)):typeof v=="boolean"?v?TR:FA:v;
const B=v=>I(v)?v:v==null?false:typeof v!="string"?!!v:(v=v.toUpperCase())==TR?true:v==FA?false:E(VE);
const K=(v,o)=>v==null?(typeof o=="number"?[0,0]:typeof o=="string"?[1,""]:[2,0]):typeof v=="number"?[0,v]:typeof v=="string"?[1,v.toLowerCase()]:[2,v?1:0];
const C=(a,b)=>{let x=K(a,b),y=K(b,a);return x[0]-y[0]||(x[1]>y[1])-(x[1]<y[1])};
const RP=s=>{let m=/^\$?([A-Z])\$?([1-9]\d{0,2})$/.exec(s);return m?{c:m[1].charCodeAt(0)-64,r:+m[2]}:null};
let S,P;
const sk=()=>{while(S[P]<"!")P++};
const sl=()=>S.slice(P);
function bin(mn){let l=un();for(;;){sk();let m=/^(<>|<=|>=|[=<>&+\-*/^])/.exec(sl());if(!m)break;let p=({"^":5,"*":4,"/":4,"+":3,"-":3,"&":2})[m[0]]||1;if(p<mn)break;P+=m[0].length;l=["o",m[0],l,bin(p+1)]}return l}
function un(){sk();if(S[P]=="-"||S[P]=="+"){let o=S[P++];return o=="-"?["o","-",["n",0],un()]:un()}let n=pr();sk();while(S[P]=="%"){P++;n=["o","/",n,["n",100]];sk()}return n}
function RM(){let m=/^\$?[A-Z]\$?[1-9]\d{0,2}/.exec(sl());if(!m)throw 0;P+=m[0].length;return m[0]}
function rr(r){if(S[P]==":"){P++;sk();let x=RP(RM());if(!x)throw 0;return["R",r.c<x.c?r.c:x.c,r.r<x.r?r.r:x.r,r.c>x.c?r.c:x.c,r.r>x.r?r.r:x.r]}return["r",r.c,r.r]}
function pr(){sk();let c=S[P];
if(c=='"'){let m=/^"((?:[^"]|"")*)"/.exec(sl());if(!m)throw 0;P+=m[0].length;return["s",m[1].replace(/""/g,'"')]}
if(c=="("){P++;let n=bin(0);sk();if(S[P++]!=")")throw 0;return n}
let m=/^[\d.]+/.exec(sl());if(m){P+=m[0].length;return["n",+m[0]]}
m=/^\$?[A-Z]\$?[1-9]\d{0,2}/.exec(sl());if(m){P+=m[0].length;return rr(RP(m[0]))}
m=/^[A-Za-z_][A-Za-z0-9_.]*/.exec(sl());if(!m)throw 0;P+=m[0].length;let id=m[0];
if(S[P]=="("){P++;let a=[];sk();if(S[P]!=")"){for(;;){a.push(bin(0));sk();if(S[P]!=",")break;P++}}if(S[P++]!=")")throw 0;return["f",id.toUpperCase(),a]}
let u=id.toUpperCase();if(u==TR)return["n",true];if(u==FA)return["n",false];
let r=RP(id);if(r)return rr(r);return E(ME)}
const PF=b=>{S=b;P=0;try{return bin(0)}catch{return E(VE)}};
function PW(t){let W={o:[]};for(let raw of t.split("\n")){if(!raw)continue;let p=raw.split("\t"),r=RP(p[0]);if(p.length<2||!r)continue;let ct=p[1],cl={ref:p[0],c:r.c,r:r.r};if(ct[0]=="=")cl.f=PF(ct.slice(1));else if(ct[0]=="'")cl.l=ct.slice(1);else if(ct==TR||ct==FA)cl.l=ct==TR;else if(/^-?\d+(\.\d+)?$/.test(ct))cl.l=+ct;else cl.l=ct;W[r.r*32+r.c]=cl;W.o.push(cl)}return W}
function EV(W){
function ND(n,add){let k=n[0];if(k=="r")add(n[2]*32+n[1]);else if(k=="R"){for(let r=n[2];r<=n[4];r++)for(let c=n[1];c<=n[3];c++)add(r*32+c)}else if(k=="o"){ND(n[2],add);ND(n[3],add)}else if(k=="f")for(let a of n[2])ND(a,add)}
let deps=new Map();
for(let cl of W.o)if(cl.f){let s=new Set();ND(cl.f,k=>{let g=W[k];if(g&&g.f)s.add(g)});deps.set(cl,s)}
let circ=new Set(),ix=new Map(),lo=new Map(),st=[],on=new Set(),n=0;
const vs=v=>{ix.set(v,n);lo.set(v,n++);st.push(v);on.add(v);for(let w of deps.get(v)){if(!ix.has(w)){vs(w);lo.set(v,Math.min(lo.get(v),lo.get(w)))}else if(on.has(w))lo.set(v,Math.min(lo.get(v),ix.get(w)))}if(lo.get(v)==ix.get(v)){let c=[],w;do{w=st.pop();on.delete(w);c.push(w)}while(w!==v);if(c.length>1||deps.get(v).has(v))for(let x of c)circ.add(x)}};
for(let cl of W.o)if(cl.f&&!ix.has(cl))vs(cl);
function CV(c,r){let cl=W[r*32+c];if(!cl)return;if(!cl.f)return cl.l;if(circ.has(cl))return E(CE);if(cl.d!=null)return cl.d;let v=ev(cl.f);return cl.d=v==null?0:v}
function RC(n){let q=n[0]=="R"?[n[1],n[2],n[3],n[4]]:n[0]=="r"?[n[1],n[2],n[1],n[2]]:null;if(!q)return null;let a=[];for(let r=q[1];r<=q[3];r++)for(let c=q[0];c<=q[2];c++)a.push(CV(c,r));a.W=q[2]-q[0]+1;a.H=q[3]-q[1]+1;a.c1=q[0];a.r1=q[1];return a}
function NM(a){let o=[];for(let x of a){let v=RC(x);if(v){for(let c of v){if(I(c))return c;if(typeof c=="number")o.push(c)}}else{let y=N(ev(x));if(I(y))return y;o.push(y)}}return o}
function LK(a,l,t,w){w=w||1;let b=-1;for(let i=0;i<a.length;i+=w){let x=a[i];if(x==null||I(x)||typeof x!=typeof l)continue;let c=C(x,l);if(t==0){if(!c)return i/w}else if(t==1){if(c<=0)b=i/w;else break}else{if(c>=0)b=i/w;else break}}return b}
function ev(n){if(I(n))return n;switch(n[0]){
case"n":case"s":return n[1];
case"r":return CV(n[1],n[2]);
case"R":return E(VE);
case"o":{let l=ev(n[2]),r=ev(n[3]),o=n[1];
if(o=="&"){let a=T(l);if(I(a))return a;let b=T(r);return I(b)?b:a+b}
if("<=>".includes(o[0])){if(I(l))return l;if(I(r))return r;let c=C(l,r);return o=="="?c==0:o=="<>"?c!=0:o=="<"?c<0:o=="<="?c<=0:o==">"?c>0:c>=0}
let a=N(l);if(I(a))return a;let b=N(r);if(I(b))return b;
if(o=="/"&&b==0)return E(DE);
let v=o=="+"?a+b:o=="-"?a-b:o=="*"?a*b:o=="/"?a/b:a**b;
if(o=="^"&&a==0&&b==0)return E(UE);
if(o=="^"&&a==0&&b<0)return E(DE);
return isFinite(v)?v:E(UE)}
case"f":{let nm=n[1],a=n[2];
let AR={IF:23,VLOOKUP:34,INDEX:23,MATCH:23,LEFT:12,RIGHT:12,LEN:11,DATE:33,YEAR:11,MONTH:11,DAY:11},q=AR[nm];
if(q&&(a.length<(q/10|0)||a.length>q%10))return E(VE);
if(nm=="IF"){let c=B(ev(a[0]));if(I(c))return c;return c?ev(a[1]):a.length==3?ev(a[2]):false}
if("SUM AVERAGE MIN MAX".includes(nm)){let x=NM(a);if(I(x))return x;let s=0,mn=1/0,mx=-1/0;for(let v of x){s+=v;if(v<mn)mn=v;if(v>mx)mx=v}return nm=="SUM"?(isFinite(s)?s:E(UE)):nm=="AVERAGE"?(x.length?(isFinite(s/x.length)?s/x.length:E(UE)):E(DE)):nm=="MIN"?(x.length?mn:0):x.length?mx:0}
if(nm=="COUNT"){let n=0;for(let x of a){let v=RC(x);if(v){for(let c of v)if(typeof c=="number")n++}else{let y=ev(x);if(typeof y=="number")n++;else if(typeof y=="boolean")n++;else if(typeof y=="string"&&PN(y)!=null)n++}}return n}
if(nm=="CONCAT"){let s="";for(let x of a){for(let v of RC(x)||[ev(x)]){let t=T(v);if(I(t))return t;s+=t}}return s}
if("LEFT RIGHT".includes(nm)){let t=T(ev(a[0]));if(I(t))return t;let k=a.length==2?N(ev(a[1])):1;if(I(k))return k;k|=0;if(k<0)return E(VE);return nm=="LEFT"?t.slice(0,k):k==0?"":t.slice(-k)}
if(nm=="LEN"){let t=T(ev(a[0]));return I(t)?t:t.length}
if(nm=="DATE"){let v=[];for(let x of a){let y=N(ev(x));if(I(y))return y;v.push(y|0)}let y=v[0];if(y<1900||y>9999)return E(UE);let mo=y*12+v[1]-1,yy=mo/12|0,s=((Date.UTC(yy,mo-yy*12,v[2])+2209161600000)/864e5)|0;return s<61||s>2958465?E(UE):s}
if("YEAR MONTH DAY".includes(nm)){let x=N(ev(a[0]));if(I(x))return x;let s=x|0;if(s<61||s>2958465)return E(UE);let t=new Date(s*864e5-2209161600000);return nm=="YEAR"?t.getUTCFullYear():nm=="MONTH"?t.getUTCMonth()+1:t.getUTCDate()}
if(nm=="VLOOKUP"){let l=ev(a[0]);if(I(l))return l;if(l==null)return E(NE);let g=RC(a[1]);if(!g)return E(VE);let ci=N(ev(a[2]));if(I(ci))return ci;let ap=a.length==4?B(ev(a[3])):true;if(I(ap))return ap;let col=ci|0;if(col<1)return E(VE);if(col>g.W)return E(RE);let k=LK(g,l,ap?1:0,g.W);if(k<0)return E(NE);return g[k*g.W+col-1]}
if(nm=="INDEX"){let g=RC(a[0]);if(!g)return E(VE);let rn=N(ev(a[1]));if(I(rn))return rn;let row=rn|0,col=1;if(a.length==3){let cn=N(ev(a[2]));if(I(cn))return cn;col=cn|0}else if(g.H==1&&g.W>1){col=row;row=1}if(row<1||col<1)return E(VE);if(row>g.H||col>g.W)return E(RE);return g[(row-1)*g.W+col-1]}
if(nm=="MATCH"){let l=ev(a[0]);if(I(l))return l;if(l==null)return E(NE);let g=RC(a[1]);if(!g)return E(VE);let t=1;if(a.length==3){let mt=N(ev(a[2]));if(I(mt))return mt;t=Math.sign(mt|0)}if(g.H!=1&&g.W!=1)return E(NE);let k=LK(g,l,t);return k<0?E(NE):k+1}
return E(ME)}}}
let out=[];for(let cl of W.o)if(cl.f)out.push([cl.ref,CV(cl.c,cl.r)]);return out}
const OV=v=>I(v)?v.e:v==null?"0":typeof v=="number"?""+v:typeof v=="string"?JSON.stringify(v):v?TR:FA;
let{MAKEFUN_INPUT_DIR:I0="/input",MAKEFUN_OUTPUT_DIR:O0="/output"}=process.env;
for(let id of f.readdirSync(I0)){let p=I0+"/"+id+"/workbook.txt";if(!f.existsSync(p))continue;let W=PW(""+f.readFileSync(p)),d=O0+"/"+id;f.mkdirSync(d,{recursive:true});f.writeFileSync(d+"/values.txt",EV(W).map(x=>x[0]+"\t"+OV(x[1])+"\n").join(""))}
