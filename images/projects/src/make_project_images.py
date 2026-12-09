import math, subprocess
W,H=1200,675
BG="none"; FG="#9a9a9a"; DIM="#777777"; Y="#d19a2a"; C="#2698ba"; B="#2698ba"; M="#d33682"
FONT="Roboto, Inter, sans-serif"
def svg(body):
    return f'''<svg xmlns="http://www.w3.org/2000/svg" width="{W}" height="{H}" viewBox="0 0 {W} {H}">
<defs>
<marker id="a" viewBox="0 0 10 10" refX="8" refY="5" markerWidth="5" markerHeight="5" orient="auto-start-reverse"><path d="M0,0 L10,5 L0,10 z" fill="{FG}"/></marker>
<marker id="ay" viewBox="0 0 10 10" refX="8" refY="5" markerWidth="5" markerHeight="5" orient="auto-start-reverse"><path d="M0,0 L10,5 L0,10 z" fill="{Y}"/></marker>
<marker id="ab" viewBox="0 0 10 10" refX="8" refY="5" markerWidth="5" markerHeight="5" orient="auto-start-reverse"><path d="M0,0 L10,5 L0,10 z" fill="{B}"/></marker>
<marker id="ac" viewBox="0 0 10 10" refX="8" refY="5" markerWidth="5" markerHeight="5" orient="auto-start-reverse"><path d="M0,0 L10,5 L0,10 z" fill="{C}"/></marker>
</defs>

<g font-family="{FONT}">{body}</g></svg>'''
def t(x,y,s,size=50,fill=FG,anchor="middle",w=500):
    return f'<text x="{x}" y="{y}" font-size="{size}" font-weight="{w}" fill="{fill}" text-anchor="{anchor}">{s}</text>'

# ---------- ADEPT: one task, two routes ----------
b=[]
lx,rx,cy=230,970,330
# endpoints
b.append(f'<rect x="{lx-90}" y="{cy-55}" width="180" height="110" rx="18" fill="none" stroke="{FG}" stroke-width="6"/>')
b.append(t(lx,cy+17,"seq",48))
b.append(f'<rect x="{rx-90}" y="{cy-55}" width="180" height="110" rx="18" fill="none" stroke="{FG}" stroke-width="6"/>')
b.append(t(rx,cy+17,"func",48))
# top route: RL policy, identical runs
for dy in (-4,0,4):
    b.append(f'<path d="M{lx+30},{cy-62} C{lx+150},{cy-230} {rx-150},{cy-230} {rx-30},{cy-66}" fill="none" stroke="{C}" stroke-width="7" opacity="{0.9 if dy==0 else 0.35}" transform="translate(0,{dy})" {"marker-end=\"url(#ac)\"" if dy==0 else ""}/>')
b.append(t(600,95,"RL policy",50,C,w=600))
# bottom route: LLM agent, wandering runs
import random; random.seed(4)
paths=[]
for k,amp in enumerate((40,55,30)):
    pts=[]
    n=9
    for i in range(n+1):
        x=lx+95+(rx-95-(lx+95))*i/n
        base=cy+35+ (math.sin(math.pi*i/n))*175
        jit=0 if i in (0,n) else random.uniform(-amp,amp)
        pts.append((x,base+jit))
    d="M"+" L".join(f"{x:.0f},{y:.0f}" for x,y in pts)
    b.append(f'<path d="{d}" fill="none" stroke="{Y}" stroke-width="6" stroke-linejoin="round" opacity="{0.95 if k==0 else 0.45}" {"marker-end=\"url(#ay)\"" if k==0 else ""}/>')
b.append(t(600,615,"LLM agent",50,Y,w=600))
open("img/adept.svg","w").write(svg("\n".join(b)))

# ---------- Assured SI: loop + independent check ----------
b=[]
cx,cy,r=430,330,185
# loop arc with arrows (4 segments)
for k in range(4):
    a0=math.radians(-90+k*90+12); a1=math.radians(-90+(k+1)*90-12)
    x0,y0=cx+r*math.cos(a0),cy+r*math.sin(a0); x1,y1=cx+r*math.cos(a1),cy+r*math.sin(a1)
    b.append(f'<path d="M{x0:.0f},{y0:.0f} A{r},{r} 0 0 1 {x1:.0f},{y1:.0f}" fill="none" stroke="{B}" stroke-width="9" marker-end="url(#ab)"/>')
for k in range(4):
    a=math.radians(-90+k*90)
    b.append(f'<circle cx="{cx+r*math.cos(a):.0f}" cy="{cy+r*math.sin(a):.0f}" r="20" fill="none" stroke="{B}" stroke-width="8"/>')
b.append(t(cx,cy-8,"self-driving",46))
b.append(t(cx,cy+48,"loop",46))
# records feed -> check
for i,yy in enumerate((cy-60,cy,cy+60)):
    b.append(f'<line x1="{cx+r+40}" y1="{yy}" x2="{790}" y2="{yy}" stroke="{DIM}" stroke-width="7" stroke-dasharray="4 16" stroke-linecap="round"/>')
# shield/check
sx,sy=900,330
b.append(f'<path d="M{sx},{sy-130} L{sx+100},{sy-90} L{sx+100},{sy+10} C{sx+100},{sy+80} {sx+45},{sy+120} {sx},{sy+140} C{sx-45},{sy+120} {sx-100},{sy+80} {sx-100},{sy+10} L{sx-100},{sy-90} Z" fill="none" stroke="{Y}" stroke-width="9" stroke-linejoin="round"/>')
b.append(f'<path d="M{sx-45},{sy+5} L{sx-10},{sy+42} L{sx+50},{sy-35}" fill="none" stroke="{Y}" stroke-width="11" stroke-linecap="round" stroke-linejoin="round"/>')
b.append(t(sx,sy+225,"assurance",50,Y,w=600))
b.append(t(cx,cy+r+95,"experiment",50,B,w=600))
open("img/assured-si.svg","w").write(svg("\n".join(b)))

# ---------- BASALT: provenance chain ----------
b=[]
xs=[245,475,705,935]; cy=380
labels=["sample","run","process","product"]
cols=[C,FG,FG,Y]
def node(i,x):
    if i==0:  # vial
        return f'<path d="M{x-28},{cy-70} L{x-28},{cy+40} A28,28 0 0 0 {x+28},{cy+40} L{x+28},{cy-70}" fill="none" stroke="{C}" stroke-width="8"/><line x1="{x-42}" y1="{cy-70}" x2="{x+42}" y2="{cy-70}" stroke="{C}" stroke-width="8" stroke-linecap="round"/><path d="M{x-28},{cy} L{x+28},{cy} L{x+28},{cy+40} A28,28 0 0 1 {x-28},{cy+40} Z" fill="{C}" opacity="0.5"/>'
    if i==1:  # instrument: spectrum
        return f'<rect x="{x-65}" y="{cy-65}" width="130" height="130" rx="16" fill="none" stroke="{FG}" stroke-width="7"/><path d="M{x-45},{cy+35} L{x-25},{cy+35} L{x-15},{cy-35} L{x-5},{cy+35} L{x+10},{cy+35} L{x+20},{cy+5} L{x+30},{cy+35} L{x+45},{cy+35}" fill="none" stroke="{FG}" stroke-width="6" stroke-linejoin="round"/>'
    if i==2:  # processing: stacked steps
        out=[]
        for o in (0,15,30):
            nxt=o+15
            mid=f"m{o}"
            mask=f'<mask id="{mid}"><rect x="0" y="0" width="1200" height="675" fill="white"/><rect x="{x-60+nxt-4}" y="{cy-60+nxt-4}" width="103" height="103" rx="16" fill="black"/></mask>' if o<30 else ""
            out.append(mask+f'<rect x="{x-60+o}" y="{cy-60+o}" width="95" height="95" rx="14" fill="none" stroke="{FG}" stroke-width="7" {"mask=\"url(#"+mid+")\"" if o<30 else ""}/>')
        return "".join(out)
    return f'<path d="M{x-50},{cy-70} L{x+20},{cy-70} L{x+50},{cy-40} L{x+50},{cy+70} L{x-50},{cy+70} Z" fill="none" stroke="{Y}" stroke-width="8" stroke-linejoin="round"/>' + "".join(f'<line x1="{x-28}" y1="{cy+yy}" x2="{x+28}" y2="{cy+yy}" stroke="{Y}" stroke-width="6" stroke-linecap="round"/>' for yy in (-10,15,40))
for i,x in enumerate(xs):
    b.append(node(i,x))
    b.append(t(x,cy+150,labels[i],46,cols[i]))
    if i<3:
        b.append(f'<line x1="{x+78}" y1="{cy}" x2="{xs[i+1]-80}" y2="{cy}" stroke="{FG}" stroke-width="6" marker-end="url(#a)"/>')
# provenance back-arc
b.append(f'<path d="M{xs[3]},{cy-100} C{xs[3]-60},{cy-240} {xs[0]+60},{cy-240} {xs[0]},{cy-110}" fill="none" stroke="{Y}" stroke-width="6" stroke-dasharray="18 14" marker-end="url(#ay)"/>')
b.append(t(590,148,"trace back",48,Y,w=600))
open("img/basalt.svg","w").write(svg("\n".join(b)))
