import{writeFileSync as z,renameSync as Y,readFileSync as q}from"node:fs";import{execFileSync as X}from"node:child_process";import d from"node:assert/strict";function ee(e){return Array.isArray(e)&&e.length===4&&e.every(Number.isFinite)&&e[0]>=0&&e[1]>=0&&Math.abs(e[2])<1&&Math.abs(e[3])<=Math.min(e[0],e[1])}const E=["ibov","ifix","idiv","sp500"],S=["433","4391","4390","195"],O=[12,36,60,120],y=e=>e==="195"?1e6:1e4;function p(e){if(!e)throw Error("Consolidado incompatível ou corrompido.")}async function $(e){const o=await crypto.subtle.digest("SHA-256",new TextEncoder().encode(JSON.stringify(e)));return Array.from(new Uint8Array(o),s=>s.toString(16).padStart(2,"0")).join("")}async function ae(e){const{h:o,...s}=e;p(e.v===1&&typeof o=="string"&&o===await $(s)),p(Object.keys(e.d).length===S.length),p(!e.b||Object.keys(e.b).every(t=>E.includes(t))),e.o!==void 0&&p(e.o&&Object.keys(e.o).length===Object.keys({...e.d,...e.b}).length);for(const[t,a]of Object.entries({...e.d,...e.b})){p(a&&/^\d{4}-(0[1-9]|1[0-2])$/.test(a.m)&&Number.isSafeInteger(a.t)&&a.t>0),p(Array.isArray(a.a)&&a.a.length>=(t in e.d?120:60)&&a.a.length<=1440&&a.a.every(r=>Number.isInteger(r)&&r>-y(t)&&r<=y(t)));const i=O.filter(r=>r<=a.a.length);p(Object.keys(a.j).length===i.length),e.o&&p(Object.keys(e.o[t]??{}).length===i.length);for(const r of i){e.o&&p(ee(e.o[t][r]));const n=a.j[r];p(n?.length===9&&n.every((c,l)=>l===5&&r===12?c===null:typeof c=="number"&&Number.isFinite(c))),p(n[0]>-1&&n[0]<=1&&n[1]>-1&&n[7]>-1&&n[8]>-1)}}if(e.s!==void 0){p(e.s&&typeof e.s=="object"&&!Array.isArray(e.s));for(const[t,a]of Object.entries(e.s))p(O.some(i=>String(i)===t)&&Array.isArray(a)&&a.length===2),p(Number.isSafeInteger(a[0])&&a[0]>=0&&Number.isFinite(a[1])&&a[1]>-1&&a[1]<=1)}return e.r!==null&&p(e.r.valor>0&&Number.isSafeInteger(e.r.centavos)&&e.r.mes>=202612&&Number.isFinite(Date.parse(e.r.instante))),e.p!==null&&p(e.p.dia>e.p.competencia&&e.p.taxa>0&&[e.p.mensal,e.p.anual,e.p.equivalente].every(t=>Number.isFinite(t)&&t>0)),e}function P(e,o){const s=performance.now(),t=Object.fromEntries(Object.entries({...e.d,...e.b}).map(([n,c])=>[n,{taxas:c.a.map(l=>l/y(n)),janelas:Object.keys(c.j).map(Number)}])),a=`# Livra.me · JeanCarloEM.com · FT-005 · I20–21
"""Calibração univariada em log-retornos, sem acesso a rede, arquivos ou nomes de ativos."""
import json
import math
import statistics as st
import sys


def ajustar(y):
    med = st.median(y)
    mad = st.median(abs(x-med) for x in y)
    centro = st.fmean(y)
    if mad == 0:
        return centro, 0, 0, 0, 0
    # Escore Z modificado de Iglewicz e Hoaglin. A série observada permanece intacta.
    raio = 3.5 * mad / .6745
    z = [min(med+raio, max(med-raio, x)) for x in y]
    sd = st.pstdev(z)
    limite = min(sd, mad)
    try:
        rho = st.linear_regression(z[:-1], z[1:]).slope
    except st.StatisticsError:
        rho = 0
    if not abs(rho) < 1:
        rho = 0
    sinal = rho * (st.fmean(z[-3:])-st.fmean(z))
    return centro, sd, mad, rho, max(-limite, min(limite, sinal))


def aceitar(base, modelo):
    # Não confundir erro absoluto menor com ausência de viés sistemático.
    return (modelo[0] < base[0] and modelo[1] <= base[1] and modelo[2] <= base[2]
            and abs(modelo[3]) <= abs(base[3]) and modelo[4] < 0 < modelo[5])


def avaliar(y, n):
    # Até 36 origens recentes. Para 120 meses sem 120 anteriores, treino expansivo.
    cortes = range(max(min(n,60),len(y)-47), len(y)-11)
    erros = {1: [[], []], 12: [[], []]}
    for t in cortes:
        centro, _, _, rho, sinal = ajustar(y[max(0,t-n):t])
        for h, (base, modelo) in erros.items():
            observado = math.expm1(math.fsum(y[t:t+h]))
            base.append(math.expm1(h*centro)-observado)
            modelo.append(math.expm1(h*centro + sinal*sum(rho**i for i in range(h)))-observado)

    def metricas(e):
        return [st.fmean(map(abs,e)), sum(v>0 for v in e), st.fmean(max(v,0) for v in e), st.fmean(e), min(e), max(e)]

    comparar = {h:[metricas(b),metricas(m)] for h,(b,m) in erros.items() if b}
    usar = len(cortes)>=12 and all(aceitar(b,m) for b,m in comparar.values())
    _, sd, mad, rho, sinal = ajustar(y[-n:])
    perfil = [round(v,10) or 0 for v in (sd,mad,rho,sinal if usar else 0)]
    if abs(perfil[2])>=1:
        perfil[2:] = [0,0]
    return perfil, dict(cortes=len(cortes), erros=comparar, sinal=usar)


def treinar(entrada):
    perfis = {}
    auditoria = {}
    for k, item in entrada.items():
        if not all(math.isfinite(x) and -1 < x <= 1 for x in item['taxas']):
            raise ValueError('Retorno fora do contrato')
        y = [math.log1p(x) for x in item['taxas']]
        perfis[k], auditoria[k] = {}, {}
        for n in item['janelas']:
            if not 12 <= n <= len(y):
                raise ValueError('Cobertura insuficiente')
            perfis[k][n], auditoria[k][n] = avaliar(y,n)
    return dict(perfis=perfis, auditoria=auditoria)


if __name__ == '__main__':
    print(json.dumps(treinar(json.load(sys.stdin)),allow_nan=False,separators=(',',':')))
`,{perfis:i,auditoria:r}=JSON.parse(X(process.platform==="win32"?"python":"python3",["-I","-X","utf8","-c",a],{env:{},input:JSON.stringify(t),encoding:"utf8",windowsHide:!0,timeout:15e3}));return o&&(o.avaliacao=r,console.error("Ajuste e validação temporal:",Math.round(performance.now()-s),"ms")),i}function H(e){if(!/^\d{4}-(0[1-9]|1[0-2])$/.test(e))throw Error("Competência inválida");return Number(e.slice(0,4))*12+Number(e.slice(5))}function T(e,o){if(!Number.isInteger(o.meses)||o.meses<1||o.meses>1440||e.length!==o.meses)throw Error("Janela incompleta");let s=0;for(const[t,a]of e.entries()){if(typeof a.mes!="string"||!Number.isFinite(a.taxa)||a.taxa>1||a.taxa<=-1||H(a.mes)!==H(o.fim)-o.meses+t+1)throw Error("Série inválida");s+=Math.log1p(a.taxa)}return Math.expm1(s/e.length)}const g=Object.freeze({base:202612,reais:3e3,limite:2,passos:[1e4,5e3,1e3,500,100,1],url:"https://servicodados.ibge.gov.br/api/v3/agregados/1737/periodos/all/variaveis/2266?localidades=N1%5Ball%5D",zona:"America/Sao_Paulo",versao:"IPCA-1737/2266 · v1",futuro:1.05}),te=e=>e%100===1?e-89:e-1;function L(e,o){const s=e/o,t=2n*(e%o);return s+BigInt(t>o||t===o&&s%2n===1n)}function G(e){const o=JSON.parse(e),s=o?.[0],t=s?.resultados?.[0],a=t?.series?.[0];if(!Array.isArray(o)||o.length!==1||s.id!=="2266"||s.unidade!=="Número-índice"||!s.variavel?.startsWith("IPCA - Número-índice")||s.resultados.length!==1||t.series.length!==1||a.localidade.id!=="1"||a.localidade.nivel.id!=="N1"||a.localidade.nome!=="Brasil")throw Error("Fonte incompatível");const i=[...e.matchAll(/"(\d{6})"\s*:/g)].map(r=>r[1]);if(i.length!==Object.keys(a.serie).length||new Set(i).size!==i.length)throw Error("Competências repetidas");if(!i.length||i.some((r,n)=>!/^\d{4}(0[1-9]|1[0-2])$/.test(r)||n&&r<=i[n-1]))throw Error("Calendário inválido");return{chaves:i,serie:a.serie}}function re(e,o){const s=G(e),t=s.chaves.filter(c=>Number(c)>=g.base);if(t[0]!==String(g.base))throw Error("Base ainda indisponível");const a=t.map((c,l)=>{const m=s.serie[c];if(!/^(19|20|21)\d\d(0[1-9]|1[0-2])$/.test(c)||+c>=o||l&&te(+c)!==+t[l-1]||typeof m!="string"||!/^\d{1,10}(\.\d{1,16})?$/.test(m)||Number(m)<=0)throw Error("Série incompleta ou inválida");const[f,h=""]=m.split(".");return BigInt(f+h.padEnd(16,"0"))}),i=Number(t.at(-1)),r=a[0],n=BigInt(g.reais*100)*a.at(-1);for(const c of g.passos){const l=BigInt(c),m=L(n,r*l)*l,f=m*r>n?m*r-n:n-m*r;if(m>0&&100n*f<=BigInt(g.limite)*n){if(m>100000000n)throw Error("Fora da escala deste estudo");return{mes:i,valor:Number(m)/100,centavos:Number(L(n,r)),passo:c/100,inicial:s.serie[g.base],final:s.serie[i],instante:new Date().toISOString()}}}throw Error("Sem referência comercial compatível")}function V(){return+new Intl.DateTimeFormat("sv-SE",{timeZone:"America/Sao_Paulo",year:"numeric",month:"2-digit"}).format(new Date).replace("-","")}async function D(e,o="application/json"){const s=await fetch(e,{cache:"no-store",credentials:"omit",referrerPolicy:"no-referrer",redirect:"error",signal:AbortSignal.timeout(1e4)});if(!s.ok||!s.body||s.headers.get("content-type")?.split(";")[0]?.trim()!==o)throw Error("Resposta inválida");const t=s.body.getReader(),a=new Uint8Array(131072);let i=0;for(;;){const r=await t.read();if(r.done)break;if(i+r.value.length>a.length)throw await t.cancel(),Error("Limite da consulta");a.set(r.value,i),i+=r.value.length}return new TextDecoder("utf-8",{fatal:!0}).decode(a.subarray(0,i))}function u(e,o){if(!/^\d{4}-(0[1-9]|1[0-2])$/.test(e))throw Error("Informe a competência.");return new Date(Date.UTC(+e.slice(0,4),+e.slice(5)-1+o,1)).toISOString().slice(0,7)}function w(){return u(String(V()).replace(/(\d{4})(\d{2})/,"$1-$2"),-1)}function oe(e){if(!["433","4390","4391","195"].includes(e.serie)||!Number.isInteger(e.meses)||e.meses<1||e.meses>120||e.serie==="195"&&u(e.fim,1-e.meses)<"2012-06"||e.fim>w()||u(e.fim,1-e.meses)<"1995-01")throw Error("Use de 1 a 120 meses fechados a partir de 1995.");const o=u(e.fim,1-e.meses).split("-").reverse().join("/"),s=e.serie==="195"?"01":new Date(Date.parse(u(e.fim,1)+"-01T00:00Z")-1).getUTCDate();return`https://api.bcb.gov.br/dados/serie/bcdata.sgs.${e.serie}/dados?formato=${e.serie==="195"?"csv":"json"}&dataInicial=01/${o}&dataFinal=${s}/${e.fim.split("-").reverse().join("/")}`}function ne(e,o,s){let t;if(e.serie==="195"){const n=o.trim().split(/\r?\n/);if(n.shift()!=='"data";"dataFim";"valor"')throw Error("Colunas incompatíveis.");t=n.map(c=>{const l=/^"(\d{2}\/\d{2}\/\d{4})";"(\d{2}\/\d{2}\/\d{4})";"(-?\d{1,3}(?:,\d{1,8})?)"$/.exec(c);if(!l)throw Error("Dados de poupança inválidos.");return{data:l[1],dataFim:l[2],valor:l[3].replace(",",".")}})}else t=JSON.parse(o);if(e.serie==="195"&&Array.isArray(t)){t=t.filter(n=>typeof n?.data=="string"&&n.data.startsWith("01/"));for(const[n,c]of t.entries()){const l=u(e.fim,2+n-e.meses);if(c.dataFim!=="01/"+l.split("-").reverse().join("/"))throw Error("Aniversário incompatível.")}}if(e.serie==="433"&&Array.isArray(t)&&t.length===e.meses-1&&t.every((n,c)=>n?.data==="01/"+u(e.fim,1+c-e.meses).split("-").reverse().join("/")))throw Error("Publicação pendente.");if(!Array.isArray(t)||t.length!==e.meses)throw Error("Janela incompleta.");const a=e.serie==="433"?G(s??"").serie:void 0;if(a&&!Object.hasOwn(a,e.fim.replace("-",""))&&Object.hasOwn(a,u(e.fim,-1).replace("-","")))throw Error("Publicação pendente.");const i=n=>{const c=a?.[n.replace("-","")];if(!c||!/^\d{1,9}(\.\d{1,16})?$/.test(c)||+c<=0)throw Error("Índice inválido.");return+c},r=t.map(({data:n,valor:c},l)=>{const m=u(e.fim,1+l-e.meses);if(n!=="01/"+m.split("-").reverse().join("/")||typeof c!="string"||!/^-?\d{1,3}(\.\d{1,8})?$/.test(c)||+c>100)throw Error("Data ou unidade incompatível.");if(a){const f=i(u(m,-1)),h=i(m);if(Math.abs(f*(1+Number(c)/100)-h)>.005*(2+Number(c)/100)+1e-8)throw Error("Divergência entre o BCB e o IBGE.")}return{mes:m,taxa:+(c+"e-2")}});return T(r,e),r}function ie(e){const o=u(e.fim,-e.meses).replace("-","");return g.url.replace("/all/","/"+o+"-"+e.fim.replace("-","")+"/")}function se(e,o){const s=o.amostra,t=T(s,e),a=c=>Math.expm1(c.reduce((l,m)=>l+Math.log1p(m.taxa),0)),i=s.length>=12?a(s.slice(-12)):void 0,r=s.length>=24?i-a(s.slice(-24,-12)):void 0,n=`SGS ${e.serie} · ${s[0].mes} a ${e.fim} · ${e.meses} meses · ${new Date(o.obtido).toISOString()}`;return{...o,origem:n,mensal:t,anual:Math.expm1(12*Math.log1p(t)),recente:i,tendencia:r,temporario:!1,media:s.reduce((c,l)=>c+l.taxa,0)/s.length,perda:-Math.expm1(-12*Math.log1p(t))}}const ce={mensal:2,anual:12},le={planos:ce};function me(e,o){if(!/^\d{4}-\d\d-\d\d$/.test(o)||!e||typeof e!="object"||"@odata.nextLink"in e||!("value"in e)||!Array.isArray(e.value))throw Error("PTAX incompleta");const s=e.value.filter(f=>f?.tipoBoletim==="Fechamento"),t=s[0];if(s.length!==1||typeof t.dataHoraCotacao!="string"||t.dataHoraCotacao.slice(0,10)!==o||typeof t.cotacaoVenda!="number"||!(t.cotacaoVenda>0)||!/^\d+(\.\d{1,10})?$/.test(String(t.cotacaoVenda)))throw Error("PTAX inválida");const[a,i=""]=String(t.cotacaoVenda).split("."),r=BigInt(a+i),n=10n**BigInt(i.length),{mensal:c,anual:l}=le.planos,m=f=>{const h=BigInt(f)*100n*r,v=h/n,x=h%n*2n,C=v+BigInt(x>n||x===n&&v%2n===1n);if(C<=0n||C>BigInt(Number.MAX_SAFE_INTEGER))throw Error("Conversão inválida");return Number(C)/100};return{mensal:m(c),anual:m(l),equivalente:m(l/12),economia:100*(12*c-l)/(12*c),competencia:o,taxa:t.cotacaoVenda}}const de={percentualSelic:45,passoPontosBase:25},fe={ipcaMais:de},{percentualSelic:j,passoPontosBase:A}=fe.ipcaMais,U=1e12;function ue(e){const o=Math.round(e*U);if(!Number.isSafeInteger(o)||o<0||!Number.isInteger(A)||A<1||!Number.isInteger(j)||j<=0||j>100)throw Error("Selic ou regra de composição inválida.");return Number(BigInt(o)*BigInt(j*100)/BigInt(U)/BigInt(A))*A}function pe(e,o,s,t){const a=l=>+l.slice(0,4)*12+Number(l.slice(5)),i=o.a.length+a(s)-a(o.m);if(i>o.a.length||i<t)return;const r=(s===o.m?o.j[t]?.[1]:void 0)??Math.expm1(12*Math.log1p(T(o.a.slice(i-t,i).map((l,m)=>({mes:u(s,m+1-t),taxa:l/1e4})),{fim:s,meses:t})));if(r<0)return;const n=ue(r),c=Math.expm1(Math.log1p(e)+Math.log1p(n/1e4)/12);if(!(!Number.isFinite(c)||c<=-1||c>1))return[n,Number(c.toFixed(12))]}const he={},k={competenciasHomologadas:he};function J(e){const o=e[433],s=e[4390],t={};for(const a of O){const i=pe(o.j[a][0],s,o.m,a);i&&(t[a]=i)}return t}const ge=e=>Number(e.toFixed(12)),_=(e,o)=>o.a.map((s,t)=>({mes:u(o.m,t+1-o.a.length),taxa:s/y(e)}));function N(e,o,s=!1){const t=_(e,o);return Object.fromEntries(O.filter(a=>a<=t.length).map(a=>{const i=t.slice(-a),r=se({serie:e,meses:a,fim:o.m},{amostra:i,obtido:o.t}),n=i.map(m=>m.taxa).sort((m,f)=>m-f),c=(n[a/2-1]+n[a/2])/2,l=s&&e==="433"?Math.expm1(Math.log1p(r.mensal)+Math.log1p(.06)/12):r.mensal;return[a,[r.mensal,r.anual,r.media,c,r.recente,r.tendencia,r.perda,l,Math.expm1(Math.log1p(r.recente)/12)].map(m=>m===void 0?null:ge(m))]}))}function Z(e,o,s,t){const a=o.at(-1).mes,i=o.map((n,c)=>{d.equal(n.mes,u(a,c+1-o.length));const l=Math.round(n.taxa*y(e));return d(Math.abs(n.taxa*y(e)-l)<1e-8,"Precisão inesperada"),l});if(d(a<=w()&&a>=u(w(),-1)&&i.length>=(E.includes(e)?60:120)),t){d(a>=t.m&&s>=t.t,"Regressão temporal");const n=new Map(_(e,t).map(c=>[c.mes,c.taxa]));for(const c of o)n.has(c.mes)&&d(Math.abs(n.get(c.mes)-c.taxa)<1e-14,"Revisão de série exige revisão humana")}const r={m:a,t:s,a:i};return{...r,j:N(e,r)}}const I=e=>new Intl.DateTimeFormat("sv-SE",{timeZone:g.zona}).format(new Date(e)),W=()=>I(Date.now());async function ve(e,o){const s=new Date(o).toISOString();if(e==="r"){const c=g.url,l=await D(c);return{x:{...re(l,V()),instante:s},bruto:{url:c,texto:l}}}const t=W(),a=k.competenciasHomologadas[t];d(a&&a<t&&/^\d{4}-\d\d-\d\d$/.test(a),"Calendário PTAX pendente");const i=a.slice(5)+"-"+a.slice(0,4),r="https://olinda.bcb.gov.br/olinda/servico/PTAX/versao/v1/odata/CotacaoMoedaPeriodo(moeda=@moeda,dataInicial=@inicio,dataFinalCotacao=@fim)?@moeda='USD'&@inicio='"+i+"'&@fim='"+i+"'&$format=json",n=await D(r);return{x:{...me(JSON.parse(n),a),dia:t,instante:s},bruto:{url:r,texto:n}}}async function be(e,o){const s={},t={},a=[];await Promise.all(S.map(async r=>{try{const{x:n,bruto:c}=await o(r);d(n.m<=w()&&n.t<=Date.now()&&n.a.every(f=>Number.isInteger(f)&&f>-y(r)&&f<=y(r))),d.deepEqual(n.j,N(r,n)),d(n.a.length>=120);const l=e?.d[r],m=l&&I(l.t)===I(n.t)&&JSON.stringify(l.a)===JSON.stringify(n.a)&&l.m===n.m;s[r]=m?l:n,m||(t[r]=c)}catch(n){if(console.warn("SGS",r,n.message.slice(0,130)),!e?.d[r])throw Error("Sem versão anterior para SGS "+r);s[r]=e.d[r],a.push(r)}}));const i={v:1,d:Object.fromEntries(S.map(r=>[r,s[r]])),r:e?.r??null,p:e?.p??null,...e?.b?{b:{...e.b}}:{}};return i.s=J(i.d),{dados:i,origens:t,falhas:a}}async function ye(e,o,s,t){for(const a of["r","p"])if(!(a==="r"&&V()<202702||a==="p"&&!k.competenciasHomologadas[W()]))try{const{x:i,bruto:r}=await ve(a,t);a==="r"&&(d(String(i.mes)===e.d[433].m.replace("-",""),"IPCA de referência defasado"),e.r&&d(i.mes>=e.r.mes&&i.inicial===e.r.inicial&&(i.mes!==e.r.mes||i.final===e.r.final)));const n=e[a];if(n&&I(n.instante)===I(t)){d.deepEqual({...i,instante:n.instante},n);continue}e[a]=i,o[a]=r}catch{s.push(a)}}function we(e,o){const s=[];for(const{data:t,sha256:a,indices:i}of o){const r=i[e];d(/^\d{4}(0[1-9]|1[0-2])$/.test(t)&&/^[a-f0-9]{64}$/.test(a)),d(r&&r.a.length===Number(t.slice(4))&&Number.isInteger(r.n)&&r.n>0,"Sem série completa"),r.a.forEach((n,c)=>{const l=t.slice(0,4)+"-"+String(c+1).padStart(2,"0");d(Number.isInteger(n)&&n>-1e4&&n<=1e4),l>="2021-12"&&s.push({mes:l,taxa:n/1e4})})}return d.equal(s[0]?.mes,"2021-12"),s}function xe(){const e=w().replace("-",""),o=[];for(let i=2021;i<Number(e.slice(0,4));i++)o.push(i+"12");o.push(e);const t=X(process.platform==="win32"?"python":"python3",["-X","utf8","-c",`# Livra.me · JeanCarloEM.com · FT-005 · I17
"""Extrai apenas as variações do benchmark em lâminas públicas ODbL."""
import csv
import hashlib
import io
import json
import sys
import urllib.request
import zipfile
from collections import Counter, defaultdict
from decimal import Decimal

INDICES = {"IBOVESPA": "ibov", "IFIX": "ifix", "IDIV": "idiv", "SP500 BR": "sp500"}


def ler(raw, data):
    arquivo = zipfile.ZipFile(io.BytesIO(raw))
    def registros(prefixo):
        nome = 'lamina_fi_' + prefixo + data + '.csv'
        if arquivo.getinfo(nome).file_size > 150_000_000:
            raise ValueError('Tamanho inesperado')
        with arquivo.open(nome) as f:
            yield from csv.DictReader(io.TextIOWrapper(f, encoding='latin1', newline=''), delimiter=';')

    def chave(r):
        return (r.get('CNPJ_FUNDO_CLASSE') or r.get('CNPJ_FUNDO'), r.get('ID_SUBCLASSE'), r['DT_COMPTC'])

    alvos = {}
    for r in registros(''):
        k = chave(r)
        if k[0] and k[2][:7].replace('-', '') == data:
            nome = INDICES.get(r['INDICE_REFER'].strip().upper())
            if nome:
                alvos[k] = nome if k not in alvos else None
    linhas = defaultdict(dict)
    for r in registros('rentab_mes_'):
        k = chave(r)
        if not alvos.get(k):
            continue
        try:
            mes = int(r['MES_RENTAB'])
            if not 1 <= mes <= int(data[4:]):
                continue  # o restante pertence ao ano anterior
            pontos = Decimal(r['PR_VARIACAO_INDICE_REFER_MES']) * 100
            if not pontos.is_finite() or not -10000 < pontos <= 10000 or pontos != int(pontos):
                raise ValueError()
            linhas[k][mes] = int(pontos) if mes not in linhas[k] else None
        except (ValueError, ArithmeticError, TypeError):
            linhas[k][0] = None

    return registros, chave, alvos, linhas


def extrair(raw, data):
    _, _, alvos, linhas = ler(raw, data)
    saida = {}
    for nome in INDICES.values():
        completas = [v for k, v in linhas.items() if alvos[k] == nome and len(v) == int(data[4:])
                     and None not in v.values() and any(v.values()) and list(v.values()).count(0) < 2]
        serie = []
        for m in range(1, int(data[4:]) + 1):
            votos = Counter(v[m] for v in completas)
            if not votos:
                break
            # Não aceitar um empate material. Tratar diferenças de até 0,01 p.p.
            # na publicação como arredondamento, escolhendo a menor moda.
            n = max(votos.values())
            modas = sorted(p for p, v in votos.items() if v == n)
            if modas[-1] - modas[0] > 1 or sum(v for p, v in votos.items() if abs(p-modas[0]) <= 1)*2 <= len(completas):
                break
            serie.append(modas[0])
        if len(serie) == int(data[4:]):
            saida[nome] = dict(a=serie, n=len(completas))
    return dict(data=data, sha256=hashlib.sha256(raw).hexdigest(), indices=saida)


def baixar(data):
    pasta = 'HIST/' if data < '201901' else ''
    url = 'https://dados.cvm.gov.br/dados/FI/DOC/LAMINA/DADOS/' + pasta + 'lamina_fi_' + data + '.zip'
    with urllib.request.urlopen(url, timeout=22) as resposta:
        if resposta.geturl() != url or resposta.status != 200:
            raise ValueError('Origem inesperada')
        raw = resposta.read(32_000_001)
        if len(raw) > 32_000_000:
            raise ValueError('Arquivo excessivo')
    return raw


if __name__ == '__main__':
    saida = []
    for data in sys.argv[1:]:
        if not (data.isdigit() and len(data) == 6 and 1 <= int(data[4:]) <= 12):
            raise ValueError('Competência inválida')
        try:
            saida.append(extrair(baixar(data), data))
        except Exception as erro:
            print('CVM', data, type(erro).__name__, file=sys.stderr)
    print(json.dumps(saida, separators=(',', ':')))
`,...o],{windowsHide:!0,timeout:19e4,encoding:"utf8",env:{}}),a=JSON.parse(t);return d.deepEqual(a.map(i=>i.data),o,"Arquivo mensal pendente"),a}function Ee(e,o,s,t,a=xe){let i;try{i=a()}catch(r){console.warn("CVM",r.message.slice(0,70)),s.push(...E);return}for(const r of E)try{const n=e.b?.[r],c=n?_(r,n).filter(m=>m.mes<"2021-12"):[],l=Z(r,[...c,...we(r,i)],t,n);if(n&&n.m===l.m&&Math.floor(t/864e5)===Math.floor(n.t/864e5))continue;(e.b??={})[r]=l,o[r]=i.map(({data:m,sha256:f,indices:h})=>({data:m,sha256:f,indices:{[r]:h[r]}}))}catch(n){console.warn("CVM",r,n.message.slice(0,80)),s.push(r)}}async function R(e){await ae(e),e.o&&d.deepEqual(e.o,P(e)),e.s&&d.deepEqual(e.s,J(e.d));for(const[s,t]of Object.entries({...e.d,...e.b})){d(t.t<=Date.now()+3e5&&t.m<=w(),"Data futura");const a=_(s,t)[0].mes;E.includes(s)?d(["2016-12","2021-12"].includes(a)):d.equal(a,s==="195"?"2012-06":"1995-01"),d.deepEqual(t.j,N(s,t,!e.s))}const o=JSON.stringify(e)+`
`;return d(Buffer.byteLength(o)<32768),o}async function K(e){const o=q(e,"utf8"),s=JSON.parse(o);return d.equal(o.replace(/\r\n$/,`
`),await R(s)),s}async function Se(e,o){const{h:s,...t}=e;for(const a of S){const i=e.d[a],r=o.d[a],n=Math.min(i.a.length,r.a.length);d.deepEqual(i.a.slice(0,n),r.a.slice(0,n),"Revisão pendente em "+a),(r.t>=i.t||r.m>i.m)&&(t.d[a]=r),d(t.d[a].m>=i.m&&t.d[a].m>=r.m,"Datas incompatíveis")}for(const[a,i]of Object.entries(o.b??{})){const r=e.b?.[a];if(!r){(t.b??={})[a]=i;continue}const n=new Map;for(const f of[r,i])for(const[h,v]of f.a.entries()){const x=u(f.m,h+1-f.a.length);n.has(x)&&d.equal(n.get(x),v,"Revisão pendente em "+a+" "+x),n.set(x,v)}const c=[...n.keys()].sort(),l=c.at(-1);d.equal(u(l,1-c.length),c[0]);const m={m:l,t:Math.max(r.t,i.t),a:c.map(f=>n.get(f))};t.b[a]={...m,j:N(a,m)}}for(const a of["p","r"]){const i=e[a],r=o[a];r&&(!i||r.instante>=i.instante)&&(t[a]=r),i&&r&&d(a==="r"?t.r.mes>=Math.max(i.mes,r.mes):t.p.dia>=i.dia&&t.p.dia>=r.dia)}return t.d[433].j=N("433",t.d[433]),t.s=J(t.d),t.o=P(t),R({...t,h:await $(t)})}async function Q(e,o,s,t=w()){const a=u(o.m,-1);let i=1;for(;i<=120&&u(t,1-i)>a;)i++;const r={serie:e,fim:t,meses:i},n=oe(r),c=e==="433"?ie(r):void 0,[l,m]=await Promise.all([D(n,e==="195"?"text/csv":void 0),c?D(c):void 0]);let f;try{f=ne(r,l,m)}catch(v){if(e==="433"&&v.message==="Publicação pendente."&&t===w()&&o.m<t)return Q(e,o,s,u(t,-1));throw v}return d.equal(f[0].mes,a),{x:Z(e,[..._(e,o).slice(0,-2),...f],s,o),bruto:{q:r,url:n,sgs:l,urlIBGE:c,ibge:m}}}const[F,M="indicadores.json",B]=process.argv.slice(2),b=await K(M);d(b.o&&b.s,"Distribuição sem projeções pré-validadas");if(F==="--conciliar")process.stdout.write(await Se(b,await K(B)));else if(F==="--verificar")console.log("Conferido",b.h);else{d.equal(F,"--atualizar");const e=Date.now(),o={},{dados:s,origens:t,falhas:a}=await be(b,async r=>{const n=await Q(r,b.d[r],e);return o[r]=n.bruto,n});Ee(s,t,a,e),s.o=P(s,t),await ye(s,t,a,e);const i=await R({...s,h:await $(s)});a.length&&console.warn("::warning::Preservados sem renovação: "+a.join(", ")),d(![...S,...E].every(r=>a.includes(r))||t.r||t.p,"Nenhuma fonte disponível"),console.log("Séries conferidas:",[...S,...E].filter(r=>!a.includes(r)).join(", ")),B&&z(B,JSON.stringify({t:e,origens:{...o,...t},falhas:a,anterior:b.h}),{flag:"wx"}),i!==JSON.stringify(b)+`
`&&(z(M+".novo",i,{flag:"wx"}),Y(M+".novo",M))}
