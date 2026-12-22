"""Rebuild the LILAC Klondike artwork with librsvg and DejaVu Serif."""
from pathlib import Path
import subprocess
ink='#192336'; red='#b32a43'; paper='#fff9e8'; gold='#e3ae4b'; lilac='#67479b'; cream='#ffe5a7'; night='#362359'
ui="Generix CADR UI,DejaVu Sans,sans-serif"
serif="DejaVu Serif,Georgia,serif"
def text(x,y,s,c=ink,size=14,font=ui,anchor="start",w=400):
 return f'<text x="{x}" y="{y}" fill="{c}" font-size="{size}" font-family="{font}" text-anchor="{anchor}" font-weight="{w}">{s}</text>'
def rect(x,y,w,h,c,r=0,st='none',t=1):
 return f'<rect x="{x}" y="{y}" width="{w}" height="{h}" rx="{r}" fill="{c}" stroke="{st}" stroke-width="{t}"/>'
def use(name,x=0,y=0,scale=1,rot=0):
 return f'<use xlink:href="#{name}" transform="translate({x} {y}) rotate({rot}) scale({scale})"/>'
def path(d,fill='none',st='none',sw=1):
 return f'<path d="{d}" fill="{fill}" stroke="{st}" stroke-width="{sw}"/>'
def circle(x,y,r,f,st='none',sw=1):
 return f'<circle cx="{x}" cy="{y}" r="{r}" fill="{f}" stroke="{st}" stroke-width="{sw}"/>'
def group(content,attr=''):
 return f'<g {attr}>{content}</g>'
def define(name,content):
 return group(content,'id="'+name+'"')
def mirror(body):
 return body+group(body,'transform="rotate(180 60 84)"')
def svg(w,h,body,attr=''):
 return f'<svg xmlns="http://www.w3.org/2000/svg" xmlns:xlink="http://www.w3.org/1999/xlink" width="{w}" height="{h}" viewBox="0 0 {w} {h}" {attr}>'+body+'</svg>'
def color(s):
 return red if s in 'DH' else ink
defs="""
<linearGradient id="ivory" x2="0.35" y2="1"><stop stop-color="#fffef4"/><stop offset="1" stop-color="#fbf1da"/></linearGradient>
<linearGradient id="purple" x2="0.5" y2="1"><stop stop-color="#392454"/><stop offset=".45" stop-color="#694596"/><stop offset="1" stop-color="#382456"/></linearGradient>
<radialGradient id="felt" cx=".48" cy=".38" r=".76"><stop stop-color="#207657"/><stop offset="1" stop-color="#0c4637"/></radialGradient>
<pattern id="weave" width="5" height="4" patternUnits="userSpaceOnUse">
 <path d="M0 1h2m1 2h2" stroke="#e6f3cb" opacity=".057"/><path d="M1 3h1m1-2h1" stroke="#011" opacity=".1"/></pattern>
<pattern id="dots" width="4" height="4" patternUnits="userSpaceOnUse"><path d="M0 0h1v1H0zm2 2h1v1H2z" fill="#161614"/></pattern>
<pattern id="net" width="10" height="12" patternUnits="userSpaceOnUse"><path d="M0 0L10 12M10 0L0 12" stroke="#ccb1eb" stroke-width=".55" opacity=".75"/><circle cx="5" cy="6" r="1.1" fill="#ffe6aa"/></pattern>
<pattern id="silk" width="8" height="8" patternUnits="userSpaceOnUse"><path d="M4 0L8 4 4 8 0 4Z" fill="#7956ac" stroke="#fcc871" stroke-width=".7"/><circle cx="4" cy="4" r="1" fill="#ffe59d"/></pattern>
"""
for s,d in dict(H="M0 10C-3 6-14-1-9-7Q-5-12 0-6Q5-12 9-7C14-1 3 6 0 10Z",D="M0-11L8.5 0 0 11-8.5 0Z",S="M0-11C-2-8-10-3-10 2C-10 7-4 9-1 5Q-1 9-5 10H5Q1 9 1 5C4 9 10 7 10 2C10-3 2-8 0-11Z",C="M-3-2C-11-14 11-14 3-2C12-6 13 8 5 7Q2 7 1 5Q1 9 5 10H-5Q-1 9-1 5Q-2 7-5 7C-13 8-12-6-3-2Z").items():
 defs+=define(s,path(d,color(s)))
defs+=define('base',rect(.5,.5,119,167,'url(#ivory)',7,'#172c2b',1)+rect(3,3,114,162,'none',5,'#decfb4',.7))
defs+=define('star',path('M0-6Q1-1 5 0Q1 1 0 6Q-1 1-5 0Q-1-1 0-6Z',cream))
# Original LILAC engraving. Rosettes, interlocked links and a lambda seal.
defs+=define('leaf',path('M0 0Q-7-5 0-13Q7-5 0 0', '#ccb1eb',cream,.6)+path('M0 0V-10','none',night,.55))
bud=''.join(use('leaf',0,0,1,i*45) for i in range(8))+circle(0,0,3,night,cream,.9)+use('star',0,0,.4)
defs+=define('bud',bud)
orn=rect(9,9,102,150,'none',2,cream,1)+rect(12,12,96,144,'url(#net)',2,cream,.65)
half=path('M14 16H106V41Q84 42 75 54H45Q36 42 14 41Z',night,cream,1)
half+=path('M16 38Q36 36 46 51L60 46 74 51Q84 36 104 38M40 18L60 36 80 18','none','#c7a7e5',1.1)
half+=use('bud',26,28,.91)+use('bud',94,28,.91)+use('star',60,25,1.25)
for i in range(2):
 half+=group(path('M10 76C44 68 1 36 36 46C66 58 22 84 21 62C21 49 34 52 30 60','none',cream,1.4)+path('M17 48Q13 65 31 66M29 43Q42 47 47 57M38 21Q48 36 59 41','none','#d3b4f5',1)+circle(30,60,2,cream)+use('star',44,33,.66),'transform="translate(120 0) scale(-1 1)"' if i else '')
half+=use('star',16,84,1)
orn+=mirror(half)+circle(60,84,37,night,cream,1.3)
for i in range(36):
 orn+=group('<ellipse cy="-28" rx="4.2" ry="7" fill="none" stroke="#d6baef" stroke-width=".85"/>',f'transform="translate(60 84) rotate({i*10})"')
orn+=circle(60,84,25,lilac,cream,1)+circle(60,84,22,night,cream,.65)
orn+=path('M47 70Q54 64 58 73L68 93Q70 97 74 93Q73 102 65 98L58 83 52 98H46L56 78 54 74Q53 70 47 70',cream)+use('star',68,76,.8)
defs+=define('back',use('base')+rect(5,5,110,158,'url(#purple)',3)+orn)
def court(rank,s):
 # Hand-drawn two-sided courts. An iris, a sword and a feather distinguish the offices.
 queen=rank=='Q'
 king=rank=='K'
 c=red if s in 'HD' else night
 cloth=('#b43247' if queen else '#274979') if s in 'HD' else ('#345777' if king else '#6e508f')
 hair='#f6bc55' if queen else '#402138' if king else '#a54331'
 skin='#ffdbb8'
 def p(d,f='none',sw=1.25,stroke=ink):
  return path(d,f,stroke,sw)
 a=rect(19,24,82,60,'#f8e7ba')
 a+=path('M20 25H100V82H20Z','#f3ddb3')
 a+=circle(60,51,27,'#f9edc9',gold,1)
 for u in range(20):
  a+=group(path('M60 25V29','none',gold,1),'transform="rotate(%s 60 51)"'%(u*18))
 # Sleeve, collar, sash
 a+=p('M19 84V72Q26 64 45 64L48 54 66 55 69 66Q89 63 101 76V84',cloth)
 a+=p('M20 76L43 65 57 84H20Z','url(#silk)')
 a+=p('M46 55L47 65 62 75 71 66 62 61 61 49Z',skin)
 a+=p('M40 61L60 74 70 63 76 67 60 84 38 68Z',gold)
 a+=p('M43 65L60 78 71 66','none',1.15,red)
 a+=p('M67 84L82 68 90 70 78 84',gold)
 a+=p('M72 84L86 69','none',1,night)
 # Curls and profile
 a+=p('M41 36Q30 42 35 49Q28 53 34 59Q29 65 36 69Q45 73 50 64Q55 64 54 54L66 37Z',hair)
 a+=p('M48 40Q51 36 66 37L68 45 73 51 68 52Q68 65 60 64L50 58 45 52Q40 47 46 46Z',skin)
 a+=p('M46 45Q55 47 57 39Q64 44 68 41L66 34 44 32 38 42 43 48Z',hair)
 a+=p('M58 45Q62 42 66 45M58 47Q62 46 65 47M44 49Q45 47 47 51','none',1.15)
 a+=circle(63,47.5,1.35,ink)+path('M60 55L68 54Q66 58 60 55',red)
 a+=circle(46,54,1.65,cream,ink,.9)
 for x,y in [(39,45),(36,54),(41,61)]:
  a+=p(f'M{x+4} {y+2}c-6 5-9-6-2-5q5 1 1 4','none',1)
 if king:
  a+=p('M50 49Q55 57 62 57L69 56Q74 67 63 73L48 66Z',hair)
  a+=p('M55 57Q63 48 72 57Q67 57 64 55Z',hair)
  a+=p('M53 57L56 66M59 61L62 69M65 61L66 66','none',1,gold)
 if queen:
  a+=p('M35 42Q26 60 39 73L30 70Q17 55 35 35Z',cloth)
  a+=p('M33 45Q24 55 34 68','none',1,cream)
  a+=circle(46,59,2.2,cream,ink,.9)
  a+=p('M46 64Q57 77 69 65','none',2,paper)
 if king or queen:
  a+=p('M37 41L31 26 44 33 49 21 55 32 64 23 65 34 73 29 68 40Q53 36 37 41Z',gold)
  a+=p('M37 37Q50 33 69 37')
  a+=p('M49 35L52 30 55 35 52 38Z',red,.9)
  for x,y in [(31,26),(49,21),(64,23),(73,29)]: a+=circle(x,y,1.8,cream,ink,.8)
 else:
  a+=p('M32 39Q26 29 40 26L54 24Q69 22 70 36Z',red)
  a+=p('M33 43L33 37Q50 30 70 34L72 40Q54 36 33 43Z',gold)
  a+=p('M43 35Q36 20 20 21L25 30 28 29 30 33Z',cloth)
  a+=p('M24 24L45 36','none',1,cream)
 if queen:
  a+=p('M87 83L87 53M87 67Q96 57 97 60Q94 69 87 69M86 64Q77 62 76 55Q84 55 86 64', '#538969')
  a+=use('bud',87,47,.77)+circle(87,47,2.5,red,ink,.8)
 elif king:
  a+=p('M84 74L83 35 87 25 91 35 90 74Z','#fff9df')
  a+=p('M87 33V69M81 63H93')
  a+=p('M82 62L79 67H95L92 62Z',gold)
 else:
  a+=p('M84 81V38H89V81',gold)
  a+=p('M87 29L78 43 87 52 96 43Z',cloth)
  a+=p('M87 34L83 42 87 46 91 42Z',gold,.9)
 a+=p('M92 84L82 81 81 74Q80 69 85 70L88 73 92 72Q95 73 92 84Z',skin)
 a+=p('M84 75L91 77M84 78L90 80','none',.9)
 a+=p('M19 84V24H101V84','none',1.4)
 return group(mirror(a),'stroke-linejoin="round" stroke-linecap="round" transform="translate(1.8 12.6) scale(.97 .85)"')
def face(code):
 rank,s=code[:-1],code[-1]
 col=color(s)
 v=use('base')
 corner=text(7,21,rank,col,18 if rank=='10' else 20,serif,'start',700)+use(s,43 if rank=='10' else 35,14,.75)
 if rank in 'KQJ':
  v+=court(rank,s)
 elif rank=='A':
  v+=use(s,60,84,3.15)+use('bud',60,82,.94)+text(60,131,'L I L A C',col,8,serif,'middle',700)
 else:
  n=int(rank)
  rows={2:[44,124],3:[44,84,124],4:[42,126],5:[42,126],6:[42,84,126],7:[42,84,126],8:[42,84,126],9:[42,70,98,126],10:[42,70,98,126]}[n]
  coords=[(x,y) for y in rows for x in ([60] if n<=3 else [33,87])]
  for y in {5:[84],7:[63],8:[63,105],9:[84],10:[56,112]}.get(n,[]): coords.append((60,y))
  assert len(coords)==n
  v+=''.join(use(s,x,y,1.11 if n<9 else 1.07,180 if y>84 else 0) for x,y in coords)
 return v+mirror(corner)

def png(rel, width, height, content, output_width):
    target = Path(__file__).resolve().parents[1] / rel
    source = svg(width, height, '<defs>' + defs + '</defs>' + content)
    subprocess.run(['rsvg-convert', '-w', str(output_width), '-o', str(target)],
                   input=source.encode(), check=True)


if __name__ == '__main__':
    faces = [face(rank+suit) for suit in 'CDHS'
             for rank in ('A','2','3','4','5','6','7','8','9','10','J','Q','K')]
    tiles = faces + [use('back')]
    # Last slot holds a table maker's mark. Four ghosted suits follow.
    stamp = path('M22 84H43M77 84H98M26 88H41M79 88H94M48 84L60 72 72 84 60 96Z',
                 'none', '#6f9f80', 1)
    tiles.append(stamp + text(60, 89, 'λ', '#87ae8b', 14, serif, 'middle', 700))
    for suit in 'CDHS':
        d = defs.split('<g id="' + suit + '">')[1].split('</g>')[0]
        tiles.append(group(d.replace(color(suit), '#579475'), 'transform="translate(60 84) scale(1.9)"'))
    atlas = ''.join(group(tile, f'transform="translate({i%9*120} {i//9*168})"')
                    for i, tile in enumerate(tiles))
    png('apps/solitaire/lilac.png', 1080, 1176, atlas, 2160)
    icon = group(use('back'), 'transform="translate(43 8) rotate(9 60 84)"')
    icon += group(face('AH'), 'transform="translate(16 12) rotate(-10 60 84)"')
    png('assets/icons/apps/solitaire.png', 192, 192, icon, 48)
