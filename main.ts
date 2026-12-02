import fs from'node:fs';
const I=process.env.MAKEFUN_INPUT_DIR??'/input',O=process.env.MAKEFUN_OUTPUT_DIR??'/output';
const V='#VALUE!',D='#DIV/0!',N='#NUM!',R='#REF!',Q='#N/A',M='#NAME?',C='#CIRC!';
const B=Date.UTC(1899,11,30);
const E=c=>({e:c}),isE=v=>v&&typeof v=='object';
const NUM=/^[+-]?(\d+\.?\d*|\.\d+)([eE][+-]?\d+)?\s*%?$/;
const ton=v=>typeof v=='number'?v:typeof v=='boolean'?v?1:0:v===null?0:isE(v)?v:(v=v.trim(),NUM.test(v)?parseFloat(v)/(v.endsWith('%')?100:1):E(V));
const tot=v=>typeof v=='string'?v:v===null?'':typeof v=='boolean'?(v?'TRUE':'FALSE'):isE(v)?v:''+Number(v.toPrecision(15));
const tob=v=>typeof v=='boolean'?v:typeof v=='number'?v!==0:v===null?false:isE(v)?v:(v=v.toLowerCase())=='true'?true:v=='false'?false:E(V);
const typ=v=>typeof v=='number'?0:typeof v=='string'?1:2;
const cmp=(a,b)=>{if(isE(a))return a;if(isE(b))return b;a??=typeof b=='number'?0:typeof b=='string'?'':false;b??=typeof a=='number'?0:typeof a=='string'?'':false;let t=typ(a),u=typ(b);if(t!==u)return t-u;if(t==1)a=a.toLowerCase(),b=b.toLowerCase();return(a>b)-(a<b)};
const TOK=/\s*(?:(\d+(?:\.\d+)?)|("(?:[^"]|"")*")|(\$?[A-Z]\$?\d+(?::\$?[A-Z]\$?\d+)?)|([A-Za-z_][\w.]*)|(<>|<=|>=|[-+*/^&=<>%(),]))/g;
let T,J;
const tok=s=>[...s.matchAll(TOK)];
const mk=s=>[s.charCodeAt(0)-65,+s.slice(1)-1];
const P=o=>({'^':5,'*':4,'/':4,'+':3,'-':3,'&':2,'=':1,'<>':1,'<':1,'>':1,'<=':1,'>=':1})[o]||0;
function pe(m){let a=ps();for(;;){let t=T[J];if(!t)break;let o=t[5];if(o=='%'){if(6<m)break;J++;a=['%',a];continue}let q=P(o);if(!q||q<m)break;J++;a=[o,a,pe(q+1)]}return a}
function ps(){let t=T[J];if(t&&t[5]=='-'){J++;return['u-',ps()]}return pr()}
function pr(){let t=T[J++];if(!t)return['e',V];if(t[1])return+t[1];if(t[2])return t[2].slice(1,-1).replaceAll('""','"');if(t[3]){let p=t[3].replaceAll('$','');if(p.includes(':')){let[a,b]=p.split(':');let A=mk(a),B=mk(b);return['g',[...A,...B]]}let m=mk(p);return['g',[...m,...m]]}if(t[4]){let w=t[4].toUpperCase();if(w=='TRUE'||w=='FALSE')return w=='TRUE';if(T[J]&&T[J][5]=='('){J++;let a=[];while(T[J][5]!=')'){a.push(pe(0));if(T[J][5]==',')J++}J++;return['f',w,a]}return['e',M]}if(t[5]=='('){let e=pe(0);if(T[J]&&T[J][5]==')')J++;return e}return['e',V]}
const parse=s=>{T=tok(s);J=0;return pe(0)};
let G=new Map();
const cell=(x,y)=>{let c=G.get(x+','+y);if(!c)return null;if(c.done)return c.v;if(c.busy)return E(C);c.busy=1;let v=ev(c.f);c.done=1;return c.v=v??0};
const isR=a=>Array.isArray(a)&&a[0]=='g';
const rg=a=>isR(a)?a[1]:0;
function cells(a){let r=[],b=a[1];for(let y=b[1];y<=b[3];y++)for(let x=b[0];x<=b[2];x++)r.push(cell(x,y));return r}
function lookup(v,vals,ty){let best=-1;for(let i=0;i<vals.length;i++){let c=vals[i];if(c===null||isE(c)||typ(c)!==typ(v))continue;let m=cmp(c,v);if(!ty&&!m)return i;if(ty){if((ty>0&&m<=0)||(ty<0&&m>=0))best=i;else break}}return best}
const gi=a=>{let v=ton(ev(a));return isE(v)?v:Math.trunc(v)};
function agg(n,A){let s=0,c=0,mn=Infinity,mx=-Infinity;for(let a of A){let R=isR(a);for(let v of R?cells(a):[ev(a)]){if(isE(v))return v;if(!R){v=ton(v);if(isE(v))return v}else if(typeof v!='number')continue;s+=v;c++;if(v<mn)mn=v;if(v>mx)mx=v}}if(n==0)return isFinite(s)?s:E(N);if(n==1)return c?s/c:E(D);return c?(n==2?mn:mx):0}
function cnt(A){let c=0;for(let a of A){let R=isR(a);for(let v of R?cells(a):[ev(a)]){if(isE(v))continue;if(typeof v=='number'||(!R&&(typeof v=='boolean'||(typeof v=='string'&&!isE(ton(v))))))c++}}return c}
function cat(A){let s='';for(let a of A){let R=isR(a);for(let v of R?cells(a):[ev(a)]){if(isE(v))return v;s+=tot(v)}}return s}
function vlk(A){if(A.length<3||A.length>4)return E(V);let t=rg(A[1]);if(!t)return E(V);let col=gi(A[2]);if(isE(col))return col;let ap=A.length>3?tob(ev(A[3])):true;if(isE(ap))return ap;if(col<1)return E(V);let[c1,r1,c2,r2]=t;if(col>c2-c1+1)return E(R);let f=mch([A[0],['g',[c1,r1,c1,r2]],ap]);if(isE(f))return f;return idx([A[1],f,col])}
function idx(A){if(A.length<2||A.length>3)return E(V);let t=rg(A[0]);if(!t)return E(V);let[c1,r1,c2,r2]=t,h=r2-r1+1,w=c2-c1+1;if(A.length==2){let a=gi(A[1]);if(isE(a))return a;A=[0,h==1&&w>1?1:a,h==1&&w>1?a:1]}let row=gi(A[1]);if(isE(row))return row;let col=gi(A[2]);if(isE(col))return col;if(row<1||col<1)return E(V);if(row>h||col>w)return E(R);return cell(c1+col-1,r1+row-1)}
function mch(A){if(A.length<2||A.length>3)return E(V);let v=ev(A[0]);if(isE(v))return v;if(v===null)return E(Q);let t=rg(A[1]);if(!t)return E(V);let ty=1;if(A.length>2){let g=gi(A[2]);if(isE(g))return g;ty=Math.sign(g)}let[c1,r1,c2,r2]=t;if(r2>r1&&c2>c1)return E(Q);let f=lookup(v,cells(A[1]),ty);return f<0?E(Q):f+1}
function lr(l,A){if(A.length<1||A.length>2)return E(V);let t=tot(ev(A[0]));if(isE(t))return t;let m=A.length>1?gi(A[1]):1;if(isE(m))return m;if(m<0)return E(V);return l?t.slice(0,m):m?t.slice(-m):''}
function dt(A){if(A.length!=3)return E(V);let p=A.map(gi);if(p.some(isE))return p.find(isE);let[y,m,d]=p;let s=Math.round((Date.UTC(y,m-1,d)-B)/864e5);return s>=61&&s<=2958465?s:E(N)}
function ymd(n,A){if(A.length!=1)return E(V);let v=gi(A[0]);if(isE(v))return v;if(v<61||v>2958465)return E(N);let d=new Date(B+v*864e5);return[d.getUTCFullYear(),d.getUTCMonth()+1,d.getUTCDate()][n]}
const H={SUM:A=>agg(0,A),AVERAGE:A=>agg(1,A),MIN:A=>agg(2,A),MAX:A=>agg(3,A),COUNT:cnt,CONCAT:cat,VLOOKUP:vlk,INDEX:idx,MATCH:mch,LEFT:A=>lr(1,A),RIGHT:A=>lr(0,A),DATE:dt,YEAR:A=>ymd(0,A),MONTH:A=>ymd(1,A),DAY:A=>ymd(2,A),IF:A=>{if(A.length<2||A.length>3)return E(V);let c=tob(ev(A[0]));if(isE(c))return c;return ev(c?A[1]:A.length>2?A[2]:false)},LEN:A=>{if(A.length!=1)return E(V);let t=ev(A[0]);if(isE(t))return t;return tot(t).length}};
function bin(o,l,r){let a=ev(l);if(isE(a))return a;let b=ev(r);if(isE(b))return b;if(o=='&')return tot(a)+tot(b);if(P(o)==1){let c=cmp(a,b);return{'=':c==0,'<>':c!=0,'<':c<0,'>':c>0,'<=':c<=0,'>=':c>=0}[o]}a=ton(a);if(isE(a))return a;b=ton(b);if(isE(b))return b;if(o!='^'){if(o=='/'&&b==0)return E(D);let x=o=='+'?a+b:o=='-'?a-b:o=='*'?a*b:a/b;return isFinite(x)?x:E(N)}if(a==0)return b==0?E(N):b<0?E(D):0;let p=Math.pow(a,b);return isFinite(p)?p:E(N)}
const un=(n,f)=>{let v=ton(ev(n[1]));if(isE(v))return v;return f(v)};
const K={g:n=>{let b=n[1];return b[0]==b[2]&&b[1]==b[3]?cell(b[0],b[1]):E(V)},f:n=>{let f=H[n[1]];return f?f(n[2]):E(M)},e:n=>E(n[1]),'%':n=>un(n,v=>v/100),'u-':n=>un(n,v=>v===0?0:-v)};
function ev(n){if(!Array.isArray(n))return n;let f=K[n[0]];return f?f(n):bin(n[0],n[1],n[2])}
const fmt=v=>isE(v)?v.e:typeof v=='number'?''+v:typeof v=='string'?JSON.stringify(v):v?'TRUE':'FALSE';
for(let id of fs.readdirSync(I)){
 let lines=fs.readFileSync(I+'/'+id+'/workbook.txt','utf8').split('\n');
 G=new Map();let ord=[];
 for(let ln of lines){if(!ln)continue;let[ref,ct]=ln.split('\t');if(ct==null)continue;let[c,r]=mk(ref),k=c+','+r;
  if(ct[0]=='='){G.set(k,{f:parse(ct.slice(1))});ord.push([ref,c,r])}
  else G.set(k,{v:ct[0]=="'"?ct.slice(1):ct=='TRUE'?true:ct=='FALSE'?false:/^-?\d+(\.\d+)?$/.test(ct)?parseFloat(ct):ct,done:1})}
 let out=ord.map(([ref,x,y])=>ref+'\t'+fmt(cell(x,y)));
 fs.mkdirSync(O+'/'+id,{recursive:true});
 fs.writeFileSync(O+'/'+id+'/values.txt',out.join('\n')+'\n');
}
