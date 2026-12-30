# Dati da scaricare: file CSV, LEGGIMI, zip e pagina docs/dati.html. Va eseguito dopo 07_dati_sito.R, dalla cartella del progetto.
import re,os,json,csv,zipfile
from pathlib import Path
P=Path("."); M=P/"docs"; O=M/"dati/csv"
def J(f):
    s=(P/f"docs/dati/{f}.js").read_text(encoding="utf8"); return json.JSONDecoder().raw_decode(s[re.search(r"window\.\w+\s*=\s*",s).end():])[0]
I,G,V,C=J("italia"),J("gruppi"),J("poverta"),J("comuni")
R=lambda f:list(csv.DictReader(open(P/"dati"/f,encoding="utf-8-sig")))
def w(f,h,r):
    r=list(r); assert r and all(len(x)==len(h) for x in r),f
    with open(O/f,"w",encoding="utf-8-sig",newline="") as o: c=csv.writer(o); c.writerow(h); c.writerows(r)
    print(f,len(r))
ri=lambda x,n=0:"" if x in("",None,"NA") else (round(float(x)) if n==0 else round(float(x),n))
FA=["zero_o_meno","0_10mila","10_15mila","15_26mila","26_55mila","55_75mila","75_120mila","oltre_120mila"]
w("redditi_comuni_fasce_2024.csv",["pro_com","comune","provincia"]+["contribuenti_"+f for f in FA]+["reddito_migliaia_euro_"+f for f in FA[1:]],([c[0],c[1],c[2]]+c[4] for c in C))
se=R("redditi_sesso_eta.csv"); ch=["contribuenti","reddito_medio","reddito_mediano","gini","p25","p90","p99","quota_50_piu_povero","quota_10_piu_ricco","quota_1_piu_ricco"]
vals=lambda x:[ri(x["n"]),ri(x["media"]),ri(x["p50"]),ri(x["gini"],3),ri(x["p25"]),ri(x["p90"]),ri(x["p99"])]+[ri(100*float(x[k]),1) for k in("quota50","quota10","quota1")]
w("redditi_donne_uomini.csv",["sesso","anno"]+ch,([x["gruppo"],x["anno"]]+vals(x) for x in se if x["gruppo"] in("Maschi","Femmine")))
w("redditi_eta.csv",["eta","anno"]+ch,([x["gruppo"].replace("oltre 64","65 e oltre").replace(" - "," a "),x["anno"]]+vals(x) for x in se if x["gruppo"] not in("Maschi","Femmine")))
w("donne_per_fascia_reddito_2024.csv",["fascia_reddito","donne_ogni_100_contribuenti"],list(zip(G["donne"]["fascia"],G["donne"]["donne"]))+[("di cui oltre 300 mila",G["oltre300"])])
i=G["istat"]
w(f"istat_reddito_famiglie_caratteristiche_{i['anno']}.csv",["caratteristica_principale_percettore","gruppo","reddito_netto_mediano_famiglia"],[("età",a,b) for a,b in zip(["meno di 35 anni","35-44","45-54","55-64","65 e oltre"],i["eta"],strict=True)]+[("titolo di studio",a,b) for a,b in zip(["elementare o nessuno","licenza media","diploma","laurea"],i["studio"],strict=True)]+[("sesso",a,b) for a,b in zip(["uomini","donne"],i["sesso"],strict=True)])
b=I["bce"]
w("bce_sintesi_trimestrale.csv",["trimestre","gini","patrimonio_medio_euro","patrimonio_mediano_euro","quota_10_piu_ricco","quota_5_piu_ricco","quota_50_piu_povero"],zip(*[b[k] for k in("trim","gini","media","mediana","top10","top5","b50")],strict=True))
w("bce_patrimonio_decimi.csv",["decimo","quota_percentuale_patrimonio_netto","trimestre"],((n+1,q,b["trim"][-1]) for n,q in enumerate(b["decimi"])))
ST={("F2M","A"):"Conti e depositi",("F3","A"):"Titoli di Stato e obbligazioni",("F511","A"):"Azioni quotate",("F51M","A"):"Quote di società non quotate",("F52","A"):"Fondi",("F61","A"):"Assicurazioni danni e altro",("F62","A"):"Assicurazioni vita",("NUB","A"):"Aziende familiari",("NUN","A"):"Case e terreni",("F4B","L"):"Mutui per la casa",("F4X","L"):"Altri debiti",("F_NNA","A"):"Totale attività",("F_NNA","L"):"Totale debiti",("NWA","N"):"Patrimonio netto"}
GR={"B50":"metà più povera","D6":"6° decimo","D7":"7° decimo","D8":"8° decimo","D9":"9° decimo","D10":"10% più ricco","_Z":"tutte le famiglie"}
w("bce_composizione_patrimonio.csv",["bene","gruppo","trimestre","milioni_euro","codice_bce"],((ST[x["strumento"],x["voce"]],GR[x["gruppo"]],x["trim"],x["valore"],x["strumento"]) for x in R("bce_composizione.csv") if (x["strumento"],x["voce"]) in ST and x["unita"]=="EUR"))
w("bce_patrimonio_lavoro_casa.csv",["caratteristica","gruppo","patrimonio_medio_euro","trimestre"],[("lavoro" if k=="lavoro" else "casa",a,v,b["trim"][-1]) for k in("lavoro","casa") for a,v in G["bce"][k].items()])
w("shiw_patrimonio_eta.csv",["eta","anno","famiglie_intervistate","patrimonio_mediano_euro_2022","intervallo_basso","intervallo_alto"],([x["eta"],x["anno"],x["n"],ri(x["mediana"]),ri(x["basso"]),ri(x["alto"])] for x in R("shiw_patrimonio_eta.csv")))
S=[("assoluta","famiglie",V["ass_fam"]),("assoluta","persone",V["ass_ind"]),("assoluta","persone fino a 17 anni",V["minori"]),("assoluta","persone di 65 anni e oltre",V["anziani"]),("relativa","persone",V["rel_ind"]),("intensità della povertà assoluta","famiglie",V["intensita"])]+[("assoluta","persone, "+k,d) for k,d in V["aree"].items()]
w("poverta_serie.csv",["misura","chi","anno","percentuale"],((m,c,y,v) for m,c,d in S for y,v in zip(d["anno"],d["v"],strict=True)))
w("poverta_gruppi.csv",["caratteristica","gruppo","unita","poverta_assoluta_percentuale","anno"],((n,k,u,v,V["anno"]) for n,kk,u in(("età","eta","persone"),("cittadinanza","cittadinanza","famiglie"),("figli","figli","famiglie"),("lavoro","lavoro","famiglie"),("titolo di studio","studio","famiglie")) for k,v in V[kk].items()))
w("poverta_regioni.csv",["regione",f"poverta_relativa_persone_{V['anno']}",f"rischio_poverta_eurostat_{V['anno_rischio']}"],([x["regione"],x["relativa"],x["rischio"]] for x in R("poverta_regioni.csv")))
w("poverta_soglie_relative.csv",["componenti_famiglia","spesa_mensile_soglia_euro","anno"],((n+1,v,V["anno"]) for n,v in enumerate(V["soglia"])))
w("prezzi_ipca.csv",["anno","indice_ipca"],I["ipca"].items())
F={"r":("Reddito","Quanto entra in un anno.",[("redditi_comuni_2024.csv","Redditi dei comuni, 2024","Contribuenti, media, mediana, percentili, Gini e quote per comune","MEF"),("redditi_comuni_2000_oggi.csv.gz","Redditi dei comuni, dal 2000","Gli stessi indicatori, tutti gli anni in un file","MEF"),("redditi_comuni_fasce_2024.csv","Contribuenti per fascia di reddito, comune per comune, 2024","Le otto fasce su cui si basano mappe e stime. Il MEF nasconde le fasce con pochissime persone: quei valori sono ricostruiti dai totali del comune, per questo alcuni hanno decimali","MEF"),("redditi_italia_regioni_province.csv","Redditi di province, regioni e Italia, dal 2000","Gli stessi indicatori per territori più grandi","MEF"),("redditi_donne_uomini.csv","Redditi di donne e uomini, dal 2016","Media, mediana, percentili, Gini e quote","MEF"),("donne_per_fascia_reddito_2024.csv","Donne ogni 100 contribuenti, per fascia di reddito, 2024","Dagli zero ai 300 mila euro e oltre","MEF"),("redditi_eta.csv","Redditi per età, dal 2016","Quattro classi di età, manca il 2017","MEF"),("istat_regioni.csv","Reddito netto delle famiglie e Gini, per regione, dal 2003","Media, mediana e Gini","Istat"),(f"istat_reddito_famiglie_caratteristiche_{i['anno']}.csv",f"Reddito netto delle famiglie per età, studio e sesso, {i['anno']}","Mediana, secondo chi guadagna di più in famiglia","Istat")]),
"p":("Patrimonio","Quanto si possiede, tolti i debiti.",[("bce_sintesi_trimestrale.csv","Patrimonio delle famiglie nel tempo, dal 2010","Media, mediana, Gini e quote, per trimestre","BCE e Banca d'Italia"),("bce_patrimonio_decimi.csv","Come si divide il patrimonio fra dieci gruppi","Ultimo trimestre; i valori dei primi quattro decimi sono ripartiti a metà nei quinti","BCE e Banca d'Italia"),("bce_composizione_patrimonio.csv","Di cosa è fatto il patrimonio e chi possiede cosa, dal 2009","Case, conti, titoli, aziende e debiti per gruppo di famiglie","BCE e Banca d'Italia"),("bce_patrimonio_lavoro_casa.csv","Patrimonio medio per lavoro e per casa","Ultimo trimestre","BCE e Banca d'Italia"),("bce_patrimonio_netto.csv","Patrimonio netto, serie complete con i codici BCE","Per chi vuole tutti i gruppi e tutte le unità di misura","BCE e Banca d'Italia"),("shiw_patrimonio_eta.csv","Patrimonio mediano per età, dal 1991","Con intervalli di incertezza","Banca d'Italia"),("shiw_patrimonio_aree.csv","Patrimonio per area geografica, dal 1991","Con intervalli di incertezza","Banca d'Italia"),("shiw_patrimonio_regioni.csv","Patrimonio per regione, 2020-2022","Con intervalli di incertezza","Banca d'Italia")]),
"v":("Povertà","Chi sta sotto una soglia.",[("poverta_serie.csv","Povertà assoluta e relativa, dal 2014","Persone, famiglie, minori, anziani e aree","Istat"),("poverta_gruppi.csv",f"Povertà assoluta per gruppo, {V['anno']}","Età, cittadinanza, figli, lavoro, titolo di studio","Istat"),("poverta_regioni.csv","Povertà relativa e rischio di povertà, per regione","Le due misure disponibili per regione","Istat ed Eurostat"),("poverta_soglie_relative.csv",f"Soglie di povertà relativa, {V['anno']}","Per numero di componenti","Istat")]),
"d":("Per tutti i temi","Serve a confrontare anni diversi.",[("prezzi_ipca.csv","Indice dei prezzi","Usato per togliere l'inflazione dai redditi","Eurostat")])}
nomi=[x[0] for v in F.values() for x in v[2]]; pres={p.name for p in O.iterdir() if p.suffix in(".csv",".gz")}
assert set(nomi)==pres,(set(nomi)^pres)
t="LE DISUGUAGLIANZE ECONOMICHE IN ITALIA - DATI\nCitare la fonte originale e: Le disuguaglianze economiche in Italia, elaborazione di David Ruffini, davidruffini.com/disuguaglianze\nCSV separati da virgola, decimali con il punto, UTF-8.\n"
import gzip
for n,(a,_,l) in F.items():
    t+=f"\n== {a.upper()} ==\n"
    for f,ti,de,fo in l:
        h=(gzip.open(O/f,"rt",encoding="utf-8-sig") if f.endswith("gz") else open(O/f,encoding="utf-8-sig")).readline().strip(); t+=f"\n{f}\n  {ti}. {de}. Fonte: {fo}.\n  Colonne: {h}\n"
(O/"LEGGIMI.txt").write_text(t,encoding="utf-8-sig")
with zipfile.ZipFile(O/"tutti_i_dati.zip","w",zipfile.ZIP_DEFLATED) as z:
    for n,v in F.items():
        for x in v[2]: z.write(O/x[0],{"r":"reddito","p":"patrimonio","v":"poverta","d":"comune"}[n]+"/"+x[0])
    z.write(O/"LEGGIMI.txt","LEGGIMI.txt")
def peso(f):
    k=os.path.getsize(O/f)/1024; return f"{k/1024:.1f} MB".replace(".",",") if k>1024 else f"{max(k,1):.0f} KB"
WID={k:f'<div class="sca"><h3>{t}</h3><p>{d}. <span>World Inequality Database</span></p><a class="bott" href="https://wid.world/country/italy/">Vai alla fonte</a></div>' for k,t,d in(("r","Quota dei più ricchi e dei più poveri, dal 1980","Non li ripubblichiamo: si scaricano dal sito del progetto"),("p","Quota dei più ricchi e dei più poveri, 1995-2016","Dalle dichiarazioni di successione. Non li ripubblichiamo: si scaricano dal sito del progetto"))}
sez="".join(f'<section class="tema {k}" data-t="{k}"><div class="w"><h2>{a}</h2><p class="int">{s} {len(l)} file.</p>'.replace("1 file.","Un file.") +"".join(f'<div class="sca"><h3>{ti}</h3><p>{de}. <span>{fo}</span></p><a class="bott" href="dati/csv/{f}" download aria-label="Scarica {ti}">{"CSV compresso" if f.endswith("gz") else "CSV"}, {peso(f)}</a></div>' for f,ti,de,fo in l)+WID.get(k,"")+"</div></section>" for k,(a,s,l) in F.items())
d=(M/"dati.html").read_text(encoding="utf8"); n=len(nomi)
testa=f'<div class="testa"><div class="w"><h1>Scarica i dati</h1><p>I dati usati nei grafici del sito: {n} file, divisi per tema. Si possono riusare citando la fonte.</p><p style="margin-top:1.2em"><a class="bott" href="dati/csv/tutti_i_dati.zip" download>Scarica tutto, {peso("tutti_i_dati.zip")}</a> &nbsp; <a class="vai" href="dati/csv/LEGGIMI.txt" download style="font-size:17px">Descrizione delle colonne</a></p><div class="filt" role="group" aria-label="Filtra per tema"><button data-f="" aria-pressed="true">Tutto</button><button data-f="r" aria-pressed="false">Reddito</button><button data-f="p" aria-pressed="false">Patrimonio</button><button data-f="v" aria-pressed="false">Povertà</button></div></div></div>'
main=f'<main>{sez}<section><div class="w"><h2>Come citarli</h2><p class="int">Indica la fonte originale e "Le disuguaglianze economiche in Italia, elaborazione di David Ruffini". Nei redditi dei comuni mediana, percentili, Gini e quote sono stime: <a href="guida.html#metodo">come sono calcolate</a>.</p></div></section></main>'
js="<script>{const b=[...document.querySelectorAll('.filt button')];b.forEach(x=>x.onclick=()=>{b.forEach(y=>y.setAttribute('aria-pressed',y===x));document.querySelectorAll('.tema').forEach(s=>s.hidden=!!x.dataset.f&&s.dataset.t!==x.dataset.f)})}</script>"
a=d.index('<div class="testa">'); z=d.index("</main>")+7; d=d[:a]+testa+main+re.sub(r"<script>\{const b=.*?</script>","",d[z:],flags=re.S).replace("</body>",js+"</body>"); (M/"dati.html").write_text(d,encoding="utf8")
print(n,"file")
