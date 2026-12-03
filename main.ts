import*as fs from'node:fs';
let E=s=>({e:s}),isE=v=>v instanceof Object,
[EV,EN,ENU,ED,ER,ENA,EC]=['#VALUE!','#N/A','#NUM!','#DIV/0!','#REF!','#NAME?','#CIRC!'].map(E),
N=v=>typeof v=='number',S=v=>typeof v=='string',B=v=>typeof v=='boolean';
function rc(n){if(n[0]=='r')return['g',n[1],n[2],n[1],n[2]];
return n[0]=='g'?['g',Math.min(n[1],n[3]),Math.min(n[2],n[4]),Math.max(n[1],n[3]),Math.max(n[2],n[4])]:null}
function lex(s){let T=[],i=0,R=/\s*(?:(\d+(?:\.\d+)?)|"((?:[^"]|"")*)"|(\$?[A-Z]\$?[1-9]\d{0,2}(?::\$?[A-Z]\$?[1-9]\d{0,2})?)(?![\w.(])|([A-Za-z_][\w.]*)|(<>|<=|>=|[-+*/^&=<>%(),]))/y,cc=x=>[x.charCodeAt(0)-64,+x.slice(1)];
while(i<s.length){let m=R.exec(s);if(!m)break;i=R.lastIndex;
if(m[1])T.push(['v',+m[1]]);
else if(m[2]!=null)T.push(['v',m[2].replaceAll('""','"')]);
else if(m[3]){let q=m[3].replaceAll('$','').split(':'),a=cc(q[0]);
T.push(q[1]?['g',...a,...cc(q[1])]:['r',...a])}
else if(m[4])T.push([4,m[4].toUpperCase()]);
else T.push([5,m[5]])}return T}
function parse(s,R){let T=lex(s),i=0,op=v=>T[i]&&T[i][0]==5&&T[i][1]==v,
P={'=':-1,'<>':-1,'<':-1,'>':-1,'<=':-1,'>=':-1,'&':0,'+':1,'-':1,'*':2,'/':2,'^':3};
function ex(m){let a=pc();
while(T[i]&&T[i][0]==5&&P[T[i][1]]>=m){let o=T[i++][1];a=['b',o,a,ex(P[o]+1)]}return a}
function pc(){let a;
if(op('-')||op('+'))a=['u',T[i++][1],pc()];
else{let k=T[i++];
if(k[0]=='v')a=k;
else if(k[0]=='r'||k[0]=='g'){R.push(k);a=k}
else if(k[0]==4){if(op('(')){i++;let g=[];
if(!op(')')){g.push(ex(-1));while(op(',')){i++;g.push(ex(-1))}}
i++;a=['f',k[1],g]}else a=k[1]=='TRUE'||k[1]=='FALSE'?['v',k[1]=='TRUE']:['w',k[1]]}
else{a=ex(-1);i++}}
while(op('%')){i++;a=['p',a]}return a}
return ex(-1)}
let K=s=>s[0]=="'"?s.slice(1):s=='TRUE'?true:s=='FALSE'?false:/^-?\d+(\.\d+)?$/.test(s)?+s:s;
function sheet(C){let G=new Map();
for(let x of C){x[4]=x[3][0]=='=';
if(x[4]){x[7]=[];x[5]=parse(x[3].slice(1),x[7])}else x[6]=K(x[3]);
G.set(x[1]+x[2]*32,x)}
let Fm=C.filter(x=>x[4]);
for(let x of Fm){let S2=new Set();
for(let n of x[7]){let q=rc(n);
for(let o of Fm)if(o[1]>=q[1]&&o[2]>=q[2]&&o[1]<=q[3]&&o[2]<=q[4])S2.add(o)}
x[8]=S2}
let Cy=new Set();
for(let x of Fm){let seen=new Set(),st=[x];
while(st.length){let v=st.pop();
for(let w of v[8]){if(w==x){Cy.add(x);st=[];break}
if(!seen.has(w)){seen.add(w);st.push(w)}}}}
let V=(c,r)=>{let x=G.get(c+r*32);
if(!x)return null;if(!x[4])return x[6];if(Cy.has(x))return EC;
if(x[6]==null){try{x[6]=ev(x[5])??0}catch(e){x[6]=e}}
return x[6]},
NR=/^\s*([+-]?(?:\d+(?:\.\d*)?|\.\d+)(?:[eE][+-]?\d+)?)\s*(%)?\s*$/,
tN=v=>{if(N(v))return v;if(v===null)return 0;if(isE(v))throw v;if(B(v))return+v;
let m=NR.exec(v);if(!m)throw EV;return m[2]?+m[1]/100:+m[1]},
tT=v=>{if(isE(v))throw v;
return S(v)?v:v===null?'':B(v)?(v?'TRUE':'FALSE'):v===0?'0':''+Number(v.toPrecision(15))},
tB=v=>{if(B(v))return v;if(isE(v))throw v;if(v===null)return false;if(N(v))return v!=0;
let z={'TRUE':true,'FALSE':false}[v.toUpperCase()];if(z==null)throw EV;return z},
rk=v=>N(v)?0:S(v)?1:2,
cmp=(a,b)=>{if(isE(a))throw a;if(isE(b))throw b;
if(a===null)a=b===null||N(b)?0:S(b)?'':false;
if(b===null)b=N(a)?0:S(a)?'':false;
let p=rk(a),q=rk(b);
return p!=q?p-q:(p==1&&(a=a.toLowerCase(),b=b.toLowerCase()),a<b?-1:a>b?1:0)},
fin=x=>isFinite(x)?x:ENU,
rv=q=>{let o=[];for(let r=q[2];r<=q[4];r++)for(let c=q[1];c<=q[3];c++)o.push(V(c,r));return o},
itr=(A,f)=>{for(let a of A){let q=rc(a);
if(q)for(let v of rv(q))f(v,1);
else{let v;try{v=ev(a)}catch(e){v=e}f(v,0)}}},
nums=A=>{let o=[];itr(A,(v,r)=>{if(r){if(isE(v))throw v;if(N(v))o.push(v)}else o.push(tN(v))});return o},
wq=A=>{let w=ev(A[0]);if(isE(w))throw w;if(w===null)throw EN;let q=rc(A[1]);if(!q)throw EV;return[w,q]},
lk=(w,vs,t)=>{let f=-1;for(let k=0;k<vs.length;k++){let x=vs[k];
if(x===null||isE(x)||rk(x)!=rk(w))continue;let d=cmp(x,w);
if(t==0){if(d==0)return k}else if(t==1?d<=0:d>=0)f=k;else break}return f},
tn=a=>Math.trunc(tN(ev(a))),sm=x=>x.reduce((a,b)=>a+b,0);
let F={
SUM:[A=>fin(sm(nums(A)))],
AVERAGE:[A=>{let x=nums(A);return x.length?fin(sm(x)/x.length):ED}],
MIN:[A=>{let x=nums(A);return x.length?x.reduce((a,b)=>a<b?a:b):0}],
MAX:[A=>{let x=nums(A);return x.length?x.reduce((a,b)=>a>b?a:b):0}],
COUNT:[A=>{let n=0;itr(A,(v,r)=>{if(N(v)||!r&&(B(v)||S(v)&&NR.test(v)))n++});return n}],
IF:[A=>{let c=tB(ev(A[0]));return c?ev(A[1]):A[2]?ev(A[2]):false},2,3],
CONCAT:[A=>{let s='';itr(A,v=>{s+=tT(v)});return s}],
LEFT:[A=>side(A,1),1,2],RIGHT:[A=>side(A,0),1,2],
LEN:[A=>tT(ev(A[0])).length,1,1],
VLOOKUP:[A=>{let[w,q]=wq(A),c=tn(A[2]);
let ap=A[3]?tB(ev(A[3])):true;
if(c<1)return EV;if(c>q[3]-q[1]+1)return ER;
let k=lk(w,rv(['g',q[1],q[2],q[1],q[4]]),ap?1:0);
return k<0?EN:V(q[1]+c-1,q[2]+k)},3,4],
INDEX:[A=>{let q=rc(A[0]);if(!q)throw EV;let r=tn(A[1]),c=1;
if(A[2])c=tn(A[2]);
else if(q[2]==q[4]&&q[3]>q[1]){c=r;r=1}
if(r<1||c<1)return EV;if(r>q[4]-q[2]+1||c>q[3]-q[1]+1)return ER;
return V(q[1]+c-1,q[2]+r-1)},2,3],
MATCH:[A=>{let[w,q]=wq(A),t=1;
if(A[2])t=Math.sign(tn(A[2]));
if(q[2]!=q[4]&&q[1]!=q[3])return EN;
let k=lk(w,rv(q),t);return k<0?EN:k+1},2,3],
DATE:[A=>{let p=A.map(tn);
if(p[0]<1900||p[0]>9999)return ENU;
let mi=p[0]*12+p[1]-1,y=Math.floor(mi/12),dt=new Date(0);
dt.setUTCFullYear(y,mi-y*12,p[2]);
let s=dt.getTime()/864e5+25569;
return s>=61&&s<=2958465?s:ENU},3,3],
YEAR:[A=>dp(A,0),1,1],MONTH:[A=>dp(A,1),1,1],DAY:[A=>dp(A,2),1,1]};
function side(A,l){let t=tT(ev(A[0])),n=A[1]?tn(A[1]):1;
if(n<0)return EV;return l?t.slice(0,n):n?t.slice(-n):''}
function dp(A,k){let n=Math.floor(tN(ev(A[0])));
if(n<61||n>2958465)return ENU;let d=new Date((n-25569)*864e5);
return[d.getUTCFullYear(),d.getUTCMonth()+1,d.getUTCDate()][k]}
function ev(n){let k=n[0];
if(k=='v')return n[1];if(k=='r')return V(n[1],n[2]);
if(k=='g'||k=='w')return k=='g'?EV:ENA;
if(k=='u'){if(n[1]=='+')return ev(n[2]);let x=tN(ev(n[2]));return x===0?0:-x}
if(k=='p')return tN(ev(n[1]))/100;
if(k=='f'){let f=F[n[1]];if(!f)return ENA;
if(f[1]&&(n[2].length<f[1]||n[2].length>f[2]))return EV;return f[0](n[2])}
let a=ev(n[2]);if(isE(a))return a;
let b;try{b=ev(n[3])}catch(e){b=e}
return bn(n[1],a,b)}
function bn(o,a,b){if(o=='&')return tT(a)+tT(b);
if(!'+-*/^&'.includes(o)){let d=cmp(a,b);
return{'=':d==0,'<>':d!=0,'<':d<0,'>':d>0,'<=':d<=0,'>=':d>=0}[o]}
let x=tN(a);
if(isE(b))return b;
let y=tN(b);
if(o=='/')return y===0?ED:fin(x/y);
if(o=='^'){if(x===0)return y===0?ENU:y<0?ED:0;
let p=Math.pow(x,y);return isNaN(p)?ENU:fin(p)}
return fin(o=='+'?x+y:o=='-'?x-y:x*y)}
return V}
let{MAKEFUN_INPUT_DIR:I,MAKEFUN_OUTPUT_DIR:O}=process.env;I??='/input';O??='/output';
for(let id of fs.readdirSync(I)){let C=[];
for(let l of fs.readFileSync(I+'/'+id+'/workbook.txt','utf8').split('\n').filter(l=>l)){
let t=l.indexOf('\t'),r=l.slice(0,t);
C.push([r,r.charCodeAt(0)-64,+r.slice(1),l.slice(t+1)])}
let V=sheet(C),L=[];
for(let x of C)if(x[3][0]=='='){let v=V(x[1],x[2]);
L.push(x[0]+'\t'+(isE(v)?v.e:B(v)?(v?'TRUE':'FALSE'):S(v)?JSON.stringify(v):String(v)))}
fs.mkdirSync(O+'/'+id,{recursive:true});
fs.writeFileSync(O+'/'+id+'/values.txt',L.length?L.join('\n')+'\n':'')}
