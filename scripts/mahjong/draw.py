"""Regenerate the Lisp in Bloom sheets and launcher icon with librsvg and DejaVu Serif."""
from pathlib import Path
import subprocess

INK = '#112f4b'
RED = '#b32e32'
GREEN = '#006347'
GOLD = '#c68e32'
BONE = '#fff2ce'
PURPLE = '#6b4581'
BLUE = '#336394'
LIGHT = '#4e9d76'
FRAME = """
<linearGradient id="ivory" x2=".4" y2="1">
<stop stop-color="#fffdf0"/><stop offset=".6" stop-color="#fff8dc"/><stop offset="1" stop-color="#f5e6bf"/></linearGradient>
<linearGradient id="jade" x2="1" y2=".4">
<stop stop-color="#5fbd97"/><stop offset=".08" stop-color="#247f68"/><stop offset=".81" stop-color="#13614f"/><stop offset="1" stop-color="#0a483a"/></linearGradient>
<linearGradient id="rim" x2="1" y2=".3">
<stop stop-color="#fff1c6"/><stop offset=".37" stop-color="#dcc79b"/><stop offset=".8" stop-color="#b39d78"/><stop offset="1" stop-color="#948262"/></linearGradient>
<g id="body">
<rect x="5" y="11" width="80" height="100" rx="8" fill="#031f20"/>
<rect x="4.5" y="9" width="80" height="100.5" rx="7" fill="url(#jade)" stroke="#09372c"/>
<path d="M6 103Q7 108 14 108H77Q83 108 83 102" fill="none" stroke="#58ac83" stroke-width="1.2"/>
<rect x="2.5" y="4.7" width="80" height="100" rx="7" fill="url(#rim)" stroke="#665a44"/>
<rect x=".7" y=".7" width="79" height="99" rx="7" fill="url(#ivory)" stroke="#695c3d" stroke-width="1.4"/>
<rect x="2.5" y="2.3" width="75" height="95" rx="5.4" fill="none" stroke="#ffffff" stroke-width="1.5"/>
<path d="M5 95Q6 97 10 97H71Q77 97 77 90V8" stroke="#dfcea9" stroke-width="1.2" fill="none"/>
</g>"""

def path(d, fill='none', stroke='none', w=1):
    return f'<path d="{d}" fill="{fill}" stroke="{stroke}" stroke-width="{w}" stroke-linecap="round" stroke-linejoin="round"/>'

def line(d, color=INK, w=2):
    return path(d, 'none', color, w)

def dot(x,y,r,c,stroke='none',w=1):
    return f'<circle cx="{x}" cy="{y}" r="{r}" fill="{c}" stroke="{stroke}" stroke-width="{w}"/>'

def at(shape,x,y,s=1,r=0):
    return f'<g transform="translate({x} {y}) rotate({r}) scale({s})">{shape}</g>'

def use(name,x=0,y=0,s=1,r=0):
    return at(f'<use xlink:href="#{name}"/>',x,y,s,r)

def label(x,y,t,color,size=13):
    return f'<text x="{x}" y="{y}" font-family="DejaVu Serif,serif" font-size="{size}" font-weight="bold" fill="{color}">{t}</text>'

def blossom(c,core=GOLD):
    petal=path("M0 1C-6-4-5-10-1-9L0-8Q5-11 5-6Q5-3 0 1",c)
    return ''.join(at(petal,0,0,1,r) for r in range(0,360,72))+dot(0,0,2.4,core)+dot(0,0,1,BONE)

def bird():
    # The one of bamboo. Tail feathers curl around the branch.
    b=line("M-29 22Q-6 19 25 11M-20 20L-29 12",INK,2)
    b+=path('M12-4C35 0 31 24 1 34Q13 28 13 24Q-4 31-18 29Q14 21 12-4',GREEN,INK,1)
    b+=line('M21 3Q30 16 9 28M15 5Q19 24-8 28',GOLD,2)
    b+=line('M-9 7L-13 20M-1 7L-4 18M-16 20L-12 19M-8 18L-3 17',RED,2)
    b+=path('M-15-25Q-9-27-5-22Q-1-16 3-17Q20-16 24 5Q16 0 13 3Q-3 21-16 7Q-23-1-16-12Q-24-18-15-25',GREEN,INK,1.6)
    b+=path('M-16-11C-17 6-7 8 1 10Q-16 16-19 2Q-21-6-16-11',RED)
    b+=path('M-7-12Q9-18 20 1Q8-1 0 5Q-12 6-7-12',BLUE,GOLD,1.4)
    b+=path('M-18-22L-27-18-18-16Z',GOLD,RED)
    b+=line('M-14-25L-17-32M-12-25L-11-34M-9-24L-5-30',RED,2)
    b+=dot(-14,-20,3.5,BONE)+dot(-14,-20,1.9,INK)
    b+=path('M-24 17Q-27 7-19 6Q-17 11-24 17M23 12Q25 6 31 8Q28 14 23 12',GREEN)
    return b

def leaf(color,vein=BONE):
    return path('M0 0Q-7-11 3-20Q9-6 0 0',color)+line('M0 0Q1-5 2-14',vein,.7)

def spray(petal=PURPLE):
    return (line("M1 1Q12-1 17-10M11-2L12-10",GREEN,1.25)+at(leaf(GREEN),7,-1,.45,-59)
            + at(leaf(LIGHT),14,-6,.46,71)+at(blossom(petal),18,-11,.56)
            + at(blossom('#a276a8'),10,-7,.36)+dot(24,-11,1.5,GOLD))

def flower(i):
    if i==0:
        a=path('M15 91Q22 63 20 55L24 45 28 60 51 42 59 22 56 43 35 63 22 90Z','#613835')
        a+=line('M35 61L52 63 68 55M24 69L15 54 10 31M33 54L40 33 34 25','#603237',2)
        for x,y,r in [(50,49,63),(19,52,-24),(31,69,56),(50,59,31),(52,32,6)]:
            a+=at(leaf(GREEN),x,y,.7,r)
        for x,y,s,c in [(16,36,.87,RED),(34,29,.63,'#dc6d6c'),(29,54,1.12,RED),
                        (50,43,.96,'#e3767a'),(60,26,.74,RED),(59,61,.92,RED),
                        (43,68,.58,'#e3767a'),(17,75,.53,RED)]:a+=at(blossom(c),x,y,s)
        return a
    if i==1:
        a=line("M34 87Q27 22 60 28M34 70Q33 42 16 37",GREEN,2.7)
        a+=path('M33 88Q28 51 10 59Q20 52 29 66Q30 47 25 42Q39 53 34 83Q48 41 67 47Q48 45 39 88Z',GREEN)
        a+=path('M36 89Q45 64 66 61Q72 59 66 79Q68 54 40 90Z',LIGHT)
        petal=path('M0 0Q-18-3-12-9Q-4-13 0 0','#99559d',PURPLE,.75)
        orchid=''.join(at(petal,0,0,1,r) for r in [0,65,112,210,289])+dot(0,0,4,RED)+line('M-2-1Q0 3 2-1',GOLD,2)
        return a+at(orchid,53,30,1.16)+at(orchid,21,35,.85)+at(orchid,40,48,.65)
    if i==2:
        a=line('M37 91Q30 60 49 42M38 70L20 50M36 73L62 58',GREEN,3)
        for x,y,r in [(34,88,-56),(39,83,44),(37,66,-66),(54,66,51),(22,57,-22)]:
            a+=at(leaf(GREEN),x,y,1.03,r)
        chrys=''
        for count,s,color in [(16,1,'#d47824'),(13,.76,'#efaa35'),(9,.48,'#ffcc61')]:
            for j in range(count):
                chrys+=at(path('M0 0Q-10-25-1-21Q3-20 0 0',color,'#aa4514',.9),0,0,s,j*360/count)
        return a+at(chrys,47,40,1.04)+at(chrys,21,49,.56)+at(chrys,57,69,.58)
    a=line('M21 91L41 21M38 92L53 44M15 77L12 32',GREEN,4.6)
    for x,y,r in [(25,74,-62),(25,74,24),(15,70,46),(14,61,-28),(34,50,-50),(34,50,24),(34,50,72),(50,53,26),(45,69,61),(41,81,33),(37,32,-78),(37,32,58)]:
        a+=at(leaf(GREEN if y%2==0 else LIGHT),x,y,1.12,r)
    return a+line('M22 75L29 77M31 53L37 55M45 62L51 64',BONE,2)

def season(i):
    if i==0:
        a=dot(54,33,12,'#d8624e')
        a+=path('M9 65Q25 35 42 56Q65 40 72 67Z',LIGHT)
        a+=path('M12 68Q26 50 43 62Q59 50 69 68Z',GREEN)
        a+=line('M19 76H62M12 81H35M39 81H54M28 86H64',BLUE,1.5)
        a+=path('M13 30Q24 30 29 36Q35 27 46 29Q34 34 29 44Q26 37 13 30',INK)
        return a+at(spray(RED),11,90,1.25,-21)+at(blossom(RED),60,72,.72)
    if i==1:
        a=line('M11 77Q32 73 62 76M13 86H52M47 82H67M36 35V78M54 65L62 43',BLUE,1.7)
        a+=path('M9 66Q21 53 42 66L21 68 39 71Q19 78 9 66M34 82Q55 62 72 69L57 75 71 76Q62 82 34 82',GREEN)
        for r in [-65,-33,0,33,65]:
            a+=at(path('M0 0Q-14-10 0-30Q14-10 0 0','#db6588' if r%2 else '#bb3e63',BONE,1.5),37,55,1,r)
        return a+dot(37,53,4,GOLD)+at(leaf(GREEN),58,62,1.15,15)
    if i==2:
        a=dot(30,37,16,'#ecb94e')+line('M18 88L43 67 53 22M45 59L18 49M29 79L58 80 66 69',INK,2.8)
        for x,y,s,r in [(25,47,.95,-28),(53,31,.89,23),(42,62,1.08,23),(60,76,.65,-19),(20,71,.55,-52)]:
            a+=at(path('M0 9L-16 5-9 1-15-12-4-6 0-19 5-6 16-10 10 1 16 5Z',RED if s>.9 else '#d46b21')+line('M0 12V-11M0 5L-9-5M0 5L10-4',GOLD,1.4),x,y,s,r)
        return a
    a=dot(22,32,9,RED)+path('M7 68L28 38 37 50 51 25 73 68Z',BLUE)
    a+=path('M17 53L28 38 37 50 51 25 63 48 53 42 48 46 47 39 38 58 28 47 26 52 25 47Z','#fefef4',INK,.7)
    a+=path('M9 74Q25 59 43 65L72 73Z',INK)
    for x,y,s in [(20,85,.74),(59,82,1.06),(39,85,.68)]:
        a+=at(path('M0-38L-10-22-5-23-14-12-7-12-17-2H17L7-12 14-12 5-23 10-22Z',GREEN)+line('M-7-24L0-30 7-24M-10-13L0-19 10-13',BONE,2),x,y,s)
    return a+line('M11 88H61M27 92H68',BLUE,1.4)

def svg(w,h,content,attrs=''):
    return f'<svg xmlns="http://www.w3.org/2000/svg" xmlns:xlink="http://www.w3.org/1999/xlink" width="{w}" height="{h}" viewBox="0 0 {w} {h}" {attrs}>'+content+'</svg>'

AZURE = '#1e5783'
LILAC = '#73418b'
WINE = '#ad2836'
CORAL = '#e4614f'
EMERALD = '#007054'
SUN = '#edb93c'
WHITE = '#fffbec'
MINT = '#71ae76'

# Engraved capitals on a common baseline. No dependency on the viewer's fonts.
ALPHABET={
'A':'M0 13L4.5 0 9 13M1.6 9H7.4',
'B':'M0 0V13H5C10 13 10 6.4 5 6.4H0M0 0H4.8C9.5 0 9.5 6.4 4.8 6.4',
'C':'M8.5 2C7-1 0-2 0 6.5S7 14 8.5 11',
'D':'M0 0V13H3Q9 13 9 6.5T3 0Z',
'E':'M8 0H0V13H8M0 6.3H6.5',
'F':'M8 0H0V13M0 6.4H6.5',
'G':'M8.2 2C6.5-1 0-1.5 0 6.5S7 14 8.5 11V7H5',
'H':'M0 0V13M9 0V13M0 6H9',
'I':'M1 0H8M4.5 0V13M1 13H8',
'J':'M2 0H9M7 0V9C7 15 0 14 0 10',
'K':'M0 0V13M8.5 0L0 8M3.5 5L9 13',
'L':'M0 0V13H8.5',
'M':'M0 13V0L4.5 8 9 0V13',
'N':'M0 13V0L9 13V0',
'O':'M0 6.5C0-2.5 9-2.5 9 6.5S0 15.5 0 6.5',
'P':'M0 13V0H5C10.5 0 10.5 7.5 5 7.5H0',
'Q':'M0 6C0-2 9-2 9 6S0 14 0 6M5.4 9L9.6 14',
'R':'M0 13V0H5C10 0 10 7 5 7H0M4 7L9 13',
'S':'M8.5 1.7C6-1 0-.6 0 3S9 5.5 9 9.5S3 14 0 11.5',
'T':'M0 0H9M4.5 0V13',
'U':'M0 0V8.5C0 14.8 9 14.8 9 8.5V0',
'V':'M0 0L4.5 13 9 0',
'W':'M0 0L1.5 13 4.5 5 7.5 13 9 0',
'Y':'M0 0L4.5 7 9 0M4.5 7V13',
':':'M6 3V3.8M6 10V10.8'}
def stamp(word,y,col,w=56,h=14,weight=2.65):
    pitch=14
    width=min(w,(len(word)*pitch-5)*1.34)
    wordpath=''.join(at(line(ALPHABET[c],col,weight),pitch*j,0) for j,c in enumerate(word))
    return f'<g transform="translate({40-width/2} {y}) scale({width/(len(word)*pitch-5)} {h/13})">{wordpath}</g>'

# A tapered brush-cut lambda. In miniature it doubles as an inlay on a feather.
def lam(c=PURPLE):
    return path('M-21-25C-12-31-7-30-3-20L12 14Q15 23 22 16Q22 29 12 27Q7 27 4 18L-2 3-12 24Q-14 28-23 26L-6-6-11-19Q-13-25-21-22Z',c)
def parens(x,y,w,h,c=INK):
    glyph=path('M10-36C-3-23-3 23 10 36Q10.5 37 9 37C-10 25-10-25 9-37Q10.5-37 10-36Z',c)
    return ''.join(f'<g transform="translate({x+d*w/2} {y}) scale({-d*h/78} {h/74})">{glyph}</g>' for d in [-1,1])
def bud(x,y,r=0,s=1):
    return at(at(leaf(GREEN),0,0,.72,-52)+at(leaf(LIGHT),0,0,.82,26)+at(blossom(PURPLE),-1,-5,.41),x,y,s,r)

def atom(c):
    return (dot(0,0,10,c)+dot(0,0,7.1,BONE)+dot(0,0,5.9,c)+
            ''.join(at(path('M0-4.8Q-3-2 0-.65Q3-2 0-4.8',BONE),0,0,1,60*k) for k in range(6))
            +dot(0,0,1.55,GOLD))
def atoms(n):
    if n==1:
        p=dot(0,0,23,GREEN,INK,2)+dot(0,0,20,'#034438',SUN,1.5)
        for j,c in enumerate([CORAL,SUN,'#75c2bc']):
            orbit='<ellipse rx="33" ry="11" fill="none" stroke="'+INK+'" stroke-width="4.6"/>'
            orbit+='<ellipse rx="33" ry="11" fill="none" stroke="'+c+'" stroke-width="2.5"/>'
            orbit+=dot(33,0,3.25,c,INK,1)+dot(32.5,-.8,1.15,WHITE)
            p+=at(orbit,0,0,1,j*120-13)
        p+=dot(0,0,11,BONE,INK,1)+at(blossom(RED),0,0,.98)
        return at(p,40,54)
    a=parens(40,55,60,71,INK)
    if n==2: pts=[(40,37,GREEN),(40,73,RED)]
    if n==3: pts=[(27,31,AZURE),(40,55,RED),(53,79,GREEN)]
    if n in [4,5]:
        pts=[(x,y,AZURE if (x==28)==(y==33) else GREEN) for x in [28,52] for y in [33,77]]
        if n==5:pts.append((40,55,RED))
    if n==6:pts=[(x,y,GREEN if y==32 else RED) for x in [28,52] for y in (32,55,78)]
    if n==7:pts=[(22,32,EMERALD),(40,37,EMERALD),(58,42,EMERALD)]+[(x,y,RED) for x in [28,52] for y in [58,79]]
    if n==8:pts=[(x,y,AZURE) for x in (28,52) for y in (29,46,63,80)]
    if n==9:pts=[(x,y,c) for x in (22.5,40,57.5) for y,c in [(31,GREEN),(55,RED),(79,AZURE)]]
    size=[0,0,1.57,1.12,1.09,1.03,1.02,.86,.77,.786][n]
    return a+''.join(at(atom(c),x,y,size) for x,y,c in pts)

def cell(c,last=False):
    # Rounded bamboo segments with two slots, a seed, and a tail link.
    box=f'<rect x="-11" y="-6.65" width="22" height="13.3" rx="2.2" stroke="{c}" stroke-width="2.6" fill="{BONE}"/>'
    box+=line('M0-6V6',c,2.1)+dot(-5.4,0,3.22,c)+dot(-6.25,-.9,1.05,SUN)
    return box+(line('M2 5L9-5',c,2.2) if last else dot(5.4,0,2,c)+line('M5 0H11',c,2))
def listbird():
    b=bird()
    b+=at(lam('#ffda68'),2,-5,.26,-14)
    return at(b,41,49,.99)+at(cell(GREEN,True),22,71,.97,-8)+at(blossom(PURPLE),12,61,.53)
def cells(n):
    if n==1:return listbird()
    # A serpentine list. The box follows the direction of the stem in each row.
    layouts={2:[1,1],3:[1,1,1],4:[2,2],5:[2,1,2],6:[2,2,2],7:[1,3,3],8:[2,2,2,2],9:[3,3,3]}
    rows=layouts[n]
    scale={2:1.59,3:1.3,4:1.14,5:1.07,6:1.05,7:.748,8:.93,9:.748}[n]
    points=[]
    for row,num in enumerate(rows):
        y=55+(row-(len(rows)-1)/2)*{2:35,3:25,4:18}[len(rows)]
        d=(-1)**row
        for k in range(num):
            x=40+d*(k-(num-1)/2)*(34 if num==2 else 21.55)
            points.append((x,y,d))
    b=''
    for j,(x,y,d) in enumerate(points[:-1]):
        u,v,e=points[j+1]
        start=x+d*(10*scale)
        end=u-e*(11*scale)
        # Horizontal joins grow into curved bamboo stems at the ends.
        if y==v:
            b+=line(f'M{start} {y}H{end}',GREEN,2.7)
        else:
            bow=34 if n<=3 else 32
            mid=40+d*bow
            yy=(y+v)/2
            b+=line(f'M{start} {y}Q{mid} {y} {mid} {yy}T{end} {v}',GREEN,2.7)
            if n in [2,3,4]:
                b+=at(leaf(LIGHT),mid,yy,.72 if n<4 else .58,-d*61)
                b+=dot(mid,yy,2.2,GOLD)
    for j,(x,y,d) in enumerate(points):
        c=(GREEN if j%2==0 or n>=7 else EMERALD) if j<n-1 else AZURE
        if n==7 and not j:c=WINE
        b+=f'<g transform="translate({x} {y}) scale({d*scale} {scale})">'+cell(c,j==n-1)+'</g>'
    if n==2:b+=bud(20,57,-27,1.15)
    if n==4:b+=bud(37,59,-15,.75)
    if n==7:b+=bud(24,34,-32,1.04)
    return b

# The nine illustrated symbols, followed by the four turns of the REPL.
OPS=['CAR','CDR','CONS','LIST','IF','LET','MAP','APPLY','QUOTE']
CYCLE=['READ','EVAL','PRINT','LOOP']

def car():
    b=path('M-22 15Q-21 4-9 0C-21-20 11-21 16-11Q17 3 26 9Q13 27-22 15',GREEN,INK,1.4)
    b+=path('M-12 0Q5-7 9 17Q-1 24-22 15Q-4 12-12 0',CORAL)
    b+=path('M-13-9L-30-3-13 0-8-6Z',SUN,RED,1.5)+line('M-28-3L-11-4',RED,1.2)
    b+=path('M-2-11Q7-18 14-10Q12-4 19 3Q13-4 4-1Z',AZURE)
    b+=line('M1 4Q15 0 19 10M6 8Q14 6 16 13',SUN,2)
    b+=dot(-5,-7,6.1,GOLD)+dot(-5,-7,4.9,WHITE)+dot(-4,-7,3.4,INK)+dot(-5,-8,1.2,WHITE)
    for x in [-9,2,14]:
        b+=line(f'M0-15L{x}-23',RED,2.3)+dot(x,-23,2,RED)
    return b+at(blossom(LILAC),24,10,.62)
def cdr():
    b=''
    for x,y,s,r,c in [(-23,-8,.83,-45,AZURE),(20,-14,.9,44,EMERALD),(0,-19,1.08,7,GREEN)]:
        quill=path('M0 14Q-16 8-10-4Q-5-14 0-15Q14-10 12-1Q13 10 0 14',c,INK,.8)
        quill+=path('M0 10Q-13 0 0-10Q14 0 0 10',SUN)+dot(0,0,5.8,INK)+dot(1,-1,3.6,BLUE)+dot(2,-2,1.5,BONE)
        b+=line(f'M-6 23Q{x} 17 {x} {y+4}',c,4.8)+line(f'M-6 23Q{x} 17 {x} {y+4}',GOLD,1)
        b+=at(quill,x,y,s,r)
    return b+at(leaf(GREEN),-5,23,.95,65)+at(blossom(PURPLE),-5,19,.57)
def cherries():
    b=line('M-15 8Q-17-5 5-21Q9-6 14 6',GREEN,3)
    b+=at(leaf(LIGHT),5,-20,1.38,126)+at(leaf(GREEN),4,-20,1.24,-108)
    b+=line('M5-22L11-25',INK,3)
    for x,y in [(-14,10),(13,6)]:
        b+=dot(x,y,13,RED,INK,1)+dot(x-2,y-2,10,CORAL)+path(f'M{x-10} {y+5}q16 3 19-11q5 11-5 16Z',RED)
        b+=line(f'M{x-7} {y-2}q1-4 5-5',BONE,2.5)
    return b+at(blossom(LILAC),7,-19,.5)
def pod():
    b=path('M-31 17Q-23 8-21 1Q-16-14 22-14L31-18Q26-10 26-5Q20 20-31 17',GREEN,INK,1.3)
    b+=path('M-26 14Q-5 15 25-12Q16 19-26 14',LIGHT)+line('M-26 14Q6 20 26-12',SUN,1.4)
    for x,y,r in [(-19,8,4.3),(-9,3,6),(4,-2,6.5),(16,-8,5.6)]:
        b+=dot(x,y,r,SUN,INK,.8)+dot(x-1.5,y-1.7,r*.39,BONE)
    return b+line("M21-12C36-26 12-29 12-20S23-18 18-21",GREEN,1.9)+at(blossom(PURPLE),-23,-3,.66)
def fork():
    b=path('M-6 22Q-2 6-20-9Q-8-6 0 1Q6-9 19-14Q5 3 5 22Z',GREEN)
    b+=line('M-1 21L1 5 12-7',GOLD,1.5)+at(leaf(GREEN),0,16,1.15,-75)+at(leaf(LIGHT),3,18,1,61)
    b+=at(blossom(RED),-17,-11,1.29)+at(blossom('#d58224'),17,-14,1.17)
    return b+line('M0 12Q-4 22-14 21M0 12Q5 20 16 21',INK,1.5)
def binding():
    b=''
    for x,y,r in [(-18,-10,-36),(19,-12,37),(0,-20,3)]:
        b+=line(f'M{-x*.6} 22L{x} {y}',GREEN,2.4)
        b+=at(leaf(GREEN),x*.26,3,1.22, -70 if x<0 else 65)
        b+=at(leaf(LIGHT),x*.38,2,.8,r*1.5)
        for cx,cy,size in [(0,-2,.62),(-4,4,.51),(4,4,.6),(0,10,.45)]:
            b+=at(blossom(LILAC if cx<=0 else '#aa70aa'),x+cx,y+cy,size,r)
    ribbon=path('M0 0C-23-17-25 6-11 4L0 0Q-11 11-21 8L-15 17Q-5 16 0 0',RED)
    b+=at(ribbon,0,7)+at(ribbon,0,7,1,185)
    return b+dot(0,7,3.6,SUN,RED,1)
def folded_map():
    b=path('M-29-12L-10-20 10-12 29-20V14L10 22-10 14-29 22Z','#e8c884',INK,2.3)
    b+=path('M-10-18L9-10V20L-10 12Z',BONE)+path('M-27-11L-11-18V-5L-27 3ZM11-1L27-16V-2L11 9',LIGHT)
    b+=line('M-27 16L-9-1 10 3 27-7',BLUE,3.1)+line('M-10-18V14M10-11V20',INK,1.2)
    b+=line('M14-17L26-5M26-17L14-5',RED,3.4)+dot(-21,8,3,RED)
    for x,y in [(-15,4),(-8,5),(-1,9),(6,10),(12,6),(16,0)]:b+=dot(x,y,1.7,RED)
    return b
def bee():
    b=path('M-2 0C-46-8-19-35-4-17Q1-10-2 0M0 0C-4-32 22-31 15-15Q12-8 0 0',BONE,BLUE,2.1)
    b+=line('M-2-2L-19-16M1-2L11-19',BLUE,1.3)
    b+=at(path('M-22 0Q-5-24 13-6V6Q-5 23-22 0',SUN,INK,1.7)+line('M-11-7Q-7-4-11 6M-3-10Q3-3-3 9',INK,4.6),0,5,1,19)
    b+=dot(13,8,8,INK)+dot(16,6,2.2,WHITE)+line('M15 4Q18-6 23-5M17 7Q22 1 27 2',INK,1.65)
    return b+at(blossom(RED),21,19,.78)+at(leaf(GREEN),21,21,.86,-92)+at(blossom(PURPLE),-24,18,.52)
def quotation():
    b=path('M-13 21C-3 12 6 2-4 1C-20-1-16-23 0-23C23-23 21 10-9 24Z',LILAC,INK,1.3)
    b+=path('M-5 17Q19-3 3-18C19-14 13 6-5 17',GOLD)+at(blossom('#dda2b0'),-2,-11,.89)
    return b+bud(-12,19,-62,.83)+bud(12,18,57,.77)
def book():
    b=path('M-31-15Q-16-18 0-10Q16-18 31-15V19Q17 14 0 23Q-17 14-31 19Z',RED,INK,1.6)
    b+=path('M-27-21Q-9-21 0-13Q9-21 27-21V12Q10 11 0 18Q-10 11-27 12Z',WHITE,INK,2)
    b+=line('M0-12V17',GOLD,2)+at(lam(LILAC),-13,-3,.47,-6)
    for y in [-11,-4,3]:b+=line(f'M7 {y+3}Q13 {y} 20 {y}',AZURE,2.4)
    return b+path('M13 1L20-1V22L16 18 13 22Z',GREEN)
def eye():
    b=''
    for j in range(12):
        b+=at(path('M-2-18L0-26 2-18Z',GOLD),0,0,1,j*30)
    b+=path('M-31 0Q0-33 31 0Q0 33-31 0',BONE,INK,2.5)+dot(0,0,15,EMERALD,INK,1.8)
    b+=dot(0,0,11,INK,SUN,1.5)+at(lam(BONE),0,0,.27)+dot(6,-7,2.25,WHITE)
    return b
def quill():
    b=line('M-28 20H23M0 14H29M9 8H26',AZURE,1.7)
    b+=path('M-18 13Q-16-28 26-24L18-15 26-17 19-8 9-5 17-4Q13 1 0 3L6 4Z',BLUE,INK,1.55)
    b+=path('M-16 10Q-6-18 24-23Q8-20-16 10',LIGHT)
    b+=line('M-21 17Q-4-8 17-19',SUN,2.65)
    return b+dot(-20,16,3,RED)+at(blossom(RED),-20,-13,.73)
def koi():
    def fish(c,mark):
        p=path('M-3-15Q4-26 16-20Q30-12 21 5Q18 13 9 17Q5 19 1 24Q4 18-1 14Q8 18 14 9Q20 0 9-4Q-2-7-3-15',c,INK,1.3)
        p+=path('M6-5Q9 4 16 2L12-4M14-20Q22-27 25-20L19-14',mark,INK,.8)
        p+=dot(3,-14,3,WHITE)+dot(3,-14,1.64,INK)+line('M8-20Q15-18 12-9M17-16Q16-9 21-8',mark,2)
        return p
    return at(fish(RED,SUN)+at(fish(EMERALD,'#93c9aa'),0,0,1,180)+dot(0,0,3.6,GOLD),0,0,1.04,26)

def emblem(i):
    picture=[car,cdr,cherries,pod,fork,binding,folded_map,bee,quotation,book,eye,quill,koi][i]()
    term=(OPS+CYCLE)[i]
    col=WINE if i<9 else AZURE
    width=min(56,15.5*len(term))
    size=[.91,.77,.93,.99,.90,.96,.92,.91,.94,.94,.96,.97,.93][i]
    result=at(picture,40,43 if i!=1 else 47,size)
    if len(term)<=3:result+=parens(40,80,59,25,col)
    return result+stamp(term,73,col,width,14,2.8)
def dragons(i):
    if i==0:
        b=parens(40,52,54,68,WINE)+stamp('NIL',43,WINE,37,19,3.3)
        b+=line('M29 68H52M36 72H47M32 77H43',AZURE,1.4)
        b+=at(blossom(RED),40,29,.83)+at(leaf(LIGHT),37,35,.61,-61)+at(leaf(GREEN),44,33,.6,51)
        return b+at(spray(RED),8,91,.85)+at(spray(RED),73,78,.74,172)
    if i==1:
        # The truth tree. The serifs of the T branch out into leaves.
        b=path('M14 26H66L68 46H64Q60 34 47 35V65Q47 80 57 82V87H23V82Q34 80 34 65V35Q20 34 16 46H12Z',GREEN,INK,.9)
        b+=line('M18 30H61M40 31V79M40 70L30 83M40 70L49 83',GOLD,1.45)
        for x,y,d in [(33,70,-1),(47,69,1)]:
            b+=line(f'M{x} {y}q{15*d}-4 {14*d}-18',GREEN,2)
            b+=at(leaf(LIGHT),x+8*d,65,.92,-d*22)+at(leaf(GREEN),x+9*d,64,.8,d*52)
            b+=at(blossom(PURPLE),x+14*d,51,.62)
        return b+at(spray(),8,91,.8)+at(spray(),72,77,.74,170)
    b=path('M14 25H66V88H14Z','none',INK,3.6)+line('M18 29H62V84H18Z',GOLD,1.6)
    for x in [14,66]:
        for y in [25,88]:b+=dot(x,y,4.3,INK)+dot(x,y,2.5,SUN)
    b+=at(lam(LILAC),40,56,.82)+bud(57,42,-12,.81)+bud(24,73,159,.8)
    return b

SEASONS=['SPRING','SUMMER','AUTUMN','WINTER']
def bonus(i):
    if i<4:
        # Four reader glyphs carved like falling petals.
        tick=path('M-3-2Q-5-8 0-8Q5-8 3-2L-1 7H-4Z',LILAC)
        comma=path('M-1-6C7-7 5 4-4 7L-5 5Q2 1-2 0Q-8-3-1-6Z',LILAC)
        spiral=line('M5 3C0 0 2-4-1-3C-6-2-4 5-1 3L2 0C8 8 11-7 1-7S-9 9 4 7',LILAC,1.9)
        mark=[tick,at(tick,0,0,1,-55),comma,at(comma,-7,0)+at(spiral,5,0,.92)][i]
        return at(flower(i),4,9,.90)+at(mark,40,13,.88 if i==3 else 1.0)
    return at(season(i-4),7,3,.812)+stamp(':'+SEASONS[i-4],82,INK,58,9,2.75)

def newface(i):
    n=i%9+1
    if i<27:
        index=label(6,18,n,[INK,GREEN,RED][i//9],16)
        motif=atoms(n) if i<9 else cells(n) if i<18 else emblem(i-18)
    elif i<31:
        index=label(6,18,'REPL'[i-27],AZURE,16)
        motif=emblem(i-18)
    elif i<34:
        index=label(6,18,['N','T','λ'][i-31],[WINE,GREEN,PURPLE][i-31],16)
        motif=dragons(i-31)
    else:
        col=LILAC if i<38 else WINE
        index=label(6,18,'F' if i<38 else 'S',col,15)+label(18,18,1+(i-34)%4,col,12)
        motif=bonus(i-34)
    return index+motif+at(spray(),55 if i>=34 else 51,16,.72 if i>=34 else .86)

boarddefs="""
<radialGradient id="silk" r=".77" cx=".48" cy=".4"><stop stop-color="#276961"/><stop offset=".7" stop-color="#124b49"/><stop offset="1" stop-color="#0a363a"/></radialGradient>
<pattern id="weave" width="6" height="6" patternUnits="userSpaceOnUse">
<path d="M0 1h2M3 4h2" stroke="#c3dfca" stroke-opacity=".06" stroke-width=".95"/>
<path d="M1 4h2M4 1h2" stroke="#05191c" stroke-opacity=".1"/></pattern>
"""

def vignette():
    # Toned embroidery on the four clear corners, with a narrow inlaid rule.
    a=line('M0 78V0H74M7 83V7H79M0 26H25V0M0 45L45 0', '#b3b77f',1.1)
    a+=path('M0 0H17L0 17Z','#b3b77f')
    s=line('M10 167Q20 71 75 47M11 139Q36 72 84 73M32 91Q59 47 43 29','#78a388',2.1)
    for x,y,r,scale in [(13,142,-13,1.95),(14,144,38,2.65),(22,116,57,1.96),
                         (30,91,-19,1.6),(36,85,34,1.5),(43,56,6,1.24),
                         (22,111,-24,1.6),(34,99,80,1.74),(60,77,56,1.1)]:
        s+=at(leaf('#68967e','#244e43'),x,y,scale,r)
    for x,y,scale in [(49,53,1.2),(58,37,1.2),(75,39,1.04),(70,56,.97),
                       (83,29,.64),(93,41,.73),(81,51,.65),(81,74,1.31),(102,64,.76),
                       (96,81,.83),(110,74,.55),(74,88,.54)]:
        s+=at(blossom('#a88bad','#d8b785'),x,y,scale)
    return f'<g opacity=".65">{a}</g><g opacity=".34">{s}</g>'

def rect(x,y,w,h,c,r=0,edge="none",sw=1):
    return f'<rect x="{x}" y="{y}" width="{w}" height="{h}" rx="{r}" fill="{c}" stroke="{edge}" stroke-width="{sw}"/>'

def silk():
    f='<defs>'+boarddefs+'<g id="flowers">'+vignette()+'</g></defs>'
    f+=rect(0,0,1156,775,'url(#silk)')+rect(0,0,1156,775,'url(#weave)')
    for x,y,mx,my in [(18,17,1,1),(1138,17,-1,1),(18,758,1,-1),(1138,758,-1,-1)]:
        f+=f'<g transform="translate({x} {y}) scale({mx} {my})">'+use('flowers')+'</g>'
    return f+rect(18,17,1120,741,'none',0,'#6f896e',.9)


def shadow(raised):
    radii = [(12,.04),(9,.08),(6,.12),(3,.19),(1,.3)] if raised else [(7,.06),(4,.11),(1,.2)]
    return ''.join(f'<g opacity="{opacity}">'+rect(43-r,56-r,86+2*r,112+2*r,'#001d17',8+r)+'</g>'
                   for r,opacity in radii)


def write(path,w,h,content,scale=1):
    subprocess.run(['rsvg-convert','-w',str(w*scale),'-o',str(path)],
                   input=svg(w,h,content).encode(),check=True)


if __name__=='__main__':
    root=Path(__file__).resolve().parents[2]
    app=root/'apps/mahjong'
    body='<defs>'+FRAME+'</defs>'
    sheet=body
    for i in range(42):
        sheet+=at(use('body')+newface(i),86*(i%7),112*(i//7))
    # The seventh row holds translucent shadows in two cells.
    sheet+=at(shadow(False),0,112*6+1,.5)+at(shadow(True),86,112*6+1,.5)
    write(app/'bloom.png',86*7,112*7,sheet,3)
    write(app/'silk.png',1156,775,silk())
    write(root/'assets/icons/apps/mahjong.png',64,64,body+
          at(use('body')+newface(9),2,11,.43,-9)+at(use('body')+newface(33),23,2,.50,3))
