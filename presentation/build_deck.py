#!/usr/bin/env python3
"""Diamond Value, editorial teaching deck (python-pptx).

Audience: smart people who have NEVER seen baseball analytics. Every term is
defined in plain English with an analogy. Editorial / FanGraphs-pro look:
serif headlines (Georgia) + sans body (Calibri), light content with dark
title/close, restrained navy + brick-red accent, native editable charts.
All figures are real, from the project's validation + autoresearch output.
"""
from pptx import Presentation
from pptx.util import Inches, Pt, Emu
from pptx.dml.color import RGBColor
from pptx.enum.text import PP_ALIGN, MSO_ANCHOR
from pptx.enum.shapes import MSO_SHAPE
from pptx.chart.data import CategoryChartData
from pptx.enum.chart import XL_CHART_TYPE, XL_LABEL_POSITION

# ---- Palette ----------------------------------------------------------------
NAVY=RGBColor(0x14,0x2A,0x3D); NAVY2=RGBColor(0x1D,0x3A,0x52)
INK=RGBColor(0x1A,0x26,0x31);  GRAY=RGBColor(0x5C,0x6B,0x7A)
HAIR=RGBColor(0xD9,0xDF,0xE6);  HAIRL=RGBColor(0xEC,0xEF,0xF3)
PAPER=RGBColor(0xFB,0xFC,0xFD); CARD=RGBColor(0xFF,0xFF,0xFF)
BRICK=RGBColor(0xB0,0x3A,0x2E); BRICKL=RGBColor(0xC9,0x6A,0x5E)
GREEN=RGBColor(0x2E,0x7D,0x5B); ICE=RGBColor(0xEC,0xF1,0xF6)
MIST=RGBColor(0x9C,0xB2,0xC6);  GOLD=RGBColor(0xC8,0x9B,0x3C)
TINT=RGBColor(0xF4,0xF1,0xEC)  # warm callout tint for "in plain terms"
SERIF="Georgia"; SANS="Calibri"

prs=Presentation(); prs.slide_width=Inches(13.333); prs.slide_height=Inches(7.5)
SW,SH=13.333,7.5; BLANK=prs.slide_layouts[6]
PAGE=[0]  # running page counter

def slide(bg=PAPER):
    s=prs.slides.add_slide(BLANK)
    r=s.shapes.add_shape(MSO_SHAPE.RECTANGLE,0,0,prs.slide_width,prs.slide_height)
    r.fill.solid(); r.fill.fore_color.rgb=bg; r.line.fill.background(); r.shadow.inherit=False
    sp=r._element; sp.getparent().remove(sp); s.shapes._spTree.insert(2,sp)
    return s

def text(s,x,y,w,h,lines,align=PP_ALIGN.LEFT,anchor=MSO_ANCHOR.TOP):
    tb=s.shapes.add_textbox(Inches(x),Inches(y),Inches(w),Inches(h))
    tf=tb.text_frame; tf.word_wrap=True; tf.vertical_anchor=anchor
    tf.margin_left=tf.margin_right=Inches(0.03); tf.margin_top=tf.margin_bottom=Inches(0.02)
    for i,ln in enumerate(lines):
        p=tf.paragraphs[0] if i==0 else tf.add_paragraph()
        p.alignment=align
        if "sa" in ln: p.space_after=Pt(ln["sa"])
        if "sb" in ln: p.space_before=Pt(ln["sb"])
        if "lh" in ln: p.line_spacing=ln["lh"]
        for rr in (ln.get("runs") or [ln]):
            run=p.add_run(); run.text=rr["t"]; f=run.font
            f.size=Pt(rr.get("sz",15)); f.name=rr.get("font",SANS)
            f.bold=rr.get("b",False); f.italic=rr.get("i",False)
            f.color.rgb=rr.get("c",INK)
            if "spc" in rr: run._r.get_or_add_rPr().set("spc",str(int(rr["spc"]*100)))
    return tb

def rect(s,x,y,w,h,fill,line=None,lw=0.75,rounded=False):
    shp=s.shapes.add_shape(MSO_SHAPE.ROUNDED_RECTANGLE if rounded else MSO_SHAPE.RECTANGLE,
        Inches(x),Inches(y),Inches(w),Inches(h))
    if fill is None: shp.fill.background()
    else: shp.fill.solid(); shp.fill.fore_color.rgb=fill
    if line is None: shp.line.fill.background()
    else: shp.line.color.rgb=line; shp.line.width=Pt(lw)
    shp.shadow.inherit=False; return shp

def kicker(s,x,y,txt,c=BRICK):
    text(s,x,y,10,0.3,[{"t":txt.upper(),"sz":12,"b":True,"c":c,"font":SANS,"spc":2}])

def hrule(s,x,y,w,c=HAIR,wt=1.0):
    ln=s.shapes.add_shape(MSO_SHAPE.RECTANGLE,Inches(x),Inches(y),Inches(w),Pt(wt))
    ln.fill.solid(); ln.fill.fore_color.rgb=c; ln.line.fill.background(); ln.shadow.inherit=False

def headline(s,txt,sz=34,c=INK,y=1.0):
    text(s,0.9,y,11.6,0.95,[{"t":txt,"sz":sz,"b":True,"c":c,"font":SERIF}])

def pagenum(s,dark=False):
    PAGE[0]+=1
    text(s,12.3,7.06,0.8,0.3,[{"t":f"{PAGE[0]:02d}","sz":10,"c":(MIST if dark else GRAY),"font":SANS}],align=PP_ALIGN.RIGHT)
    text(s,0.92,7.06,7,0.3,[{"t":"DIAMOND VALUE  ·  Optimal Lineup Engine","sz":9,"c":(MIST if dark else GRAY),"font":SANS,"spc":1}])

def plain_box(s,x,y,w,h,label,body,labelc=BRICK):
    """Warm-tinted 'in plain terms / analogy' callout."""
    rect(s,x,y,w,h,TINT,rounded=False)
    rect(s,x,y,0.06,h,BRICK)
    text(s,x+0.3,y+0.16,w-0.55,0.3,[{"t":label.upper(),"sz":10.5,"b":True,"c":labelc,"font":SANS,"spc":1.5}])
    text(s,x+0.3,y+0.5,w-0.55,h-0.6,[{"t":body,"sz":13.5,"c":INK,"font":SANS,"lh":1.2,"i":True}])

CODEBG=RGBColor(0x0B,0x18,0x24); CODEGREEN=RGBColor(0x6E,0xD0,0x9B)
CODEBLUE=RGBColor(0x7F,0xB8,0xE6); CODEGRAY=RGBColor(0x8A,0x9A,0xA8)
def code_block(s,x,y,w,h,title,code_lines):
    """Dark monospace code panel. code_lines = list of (text, color)."""
    rect(s,x,y,w,h,CODEBG,rounded=False)
    rect(s,x,y,w,0.34,RGBColor(0x16,0x29,0x3A))
    # window dots
    for j,dc in enumerate([RGBColor(0xE0,0x6C,0x60),RGBColor(0xE0,0xB1,0x4F),RGBColor(0x6E,0xC0,0x6E)]):
        o=s.shapes.add_shape(MSO_SHAPE.OVAL,Inches(x+0.18+j*0.22),Inches(y+0.11),Inches(0.12),Inches(0.12))
        o.fill.solid(); o.fill.fore_color.rgb=dc; o.line.fill.background(); o.shadow.inherit=False
    text(s,x+0.95,y+0.02,w-1.1,0.3,[{"t":title,"sz":10.5,"c":CODEGRAY,"font":"Consolas","spc":0.5}],anchor=MSO_ANCHOR.MIDDLE)
    lines=[{"t":t,"sz":11.5,"c":c,"font":"Consolas","lh":1.32,"sa":0} for (t,c) in code_lines]
    text(s,x+0.28,y+0.46,w-0.5,h-0.55,lines)


# ============================================================ 1 — COVER
s=slide(NAVY)
rect(s,0.92,0.92,3.0,0.02,BRICK)
text(s,0.92,1.05,9,0.4,[{"t":"A QUANTITATIVE BASEBALL PROJECT","sz":12,"b":True,"c":BRICKL,"font":SANS,"spc":3}])
text(s,0.88,2.3,11.4,2.2,[
    {"t":"Diamond Value","sz":60,"b":True,"c":ICE,"font":SERIF,"sa":4},
    {"t":"A 50-Year MLB Optimal Lineup Engine","sz":26,"c":MIST,"font":SERIF,"i":True}])
text(s,0.92,4.65,11.0,0.8,[{"t":"How a computer learned to pick the best baseball "
    "lineup for any day in history, explained from the ground up, for anyone.",
    "sz":15,"c":MIST,"font":SANS,"lh":1.25}])
hrule(s,0.92,5.95,11.5,NAVY2,1.2)
for i,(v,l) in enumerate([("74,504","LINEUPS BUILT"),("1976–2025","SEASONS"),
                          ("13/13","TESTS PASSED"),("2,119","PLAYERS")]):
    bx=0.92+i*2.95
    text(s,bx,6.2,2.8,0.9,[{"t":v,"sz":28,"b":True,"c":ICE,"font":SERIF,"sa":0},
                           {"t":l,"sz":10,"c":MIST,"font":SANS,"spc":1.5}])


# ============================================================ 2 — AGENDA
s=slide(PAPER)
kicker(s,0.92,0.7,"What we'll cover")
headline(s,"A tour, start to finish")
text(s,0.92,1.95,11.3,0.5,[{"t":"No baseball or statistics background needed, "
    "every idea is built up from scratch.","sz":15,"c":GRAY,"font":SANS}])
hrule(s,0.92,2.55,11.5)
ag=[("01","The big idea","What this project is, in one breath"),
    ("02","Baseball, briefly","Lineups, positions, and why order matters"),
    ("03","The statistics that matter","Why batting average isn't enough, and what beats it"),
    ("04","Behind the build","The tools, data, and pipeline that made it real"),
    ("05","Lineups & proof","Building the best nine and testing it against the experts"),
    ("06","The experiment","An honest look at an optimization that failed")]
for i,(n,h,d) in enumerate(ag):
    cx=0.92+(i%2)*6.0; cy=2.85+(i//2)*1.35
    text(s,cx,cy,0.9,0.7,[{"t":n,"sz":24,"b":True,"c":BRICK,"font":SERIF}])
    text(s,cx+0.95,cy-0.02,4.9,0.5,[{"t":h,"sz":17,"b":True,"c":INK,"font":SERIF}])
    text(s,cx+0.95,cy+0.48,4.9,0.7,[{"t":d,"sz":12.5,"c":GRAY,"font":SANS,"lh":1.15}])
pagenum(s)


# ============================================================ 3 — BIG IDEA
s=slide(NAVY)
kicker(s,0.92,0.9,"The big idea",c=BRICKL)
text(s,0.9,1.7,11.6,2.6,[
    {"t":"For every single day of the last 50 years, this system picks the "
        "best 9-player lineup in baseball.","sz":30,"b":True,"c":ICE,"font":SERIF,"lh":1.2,"sa":10},
    {"t":"It uses only the information that existed on that day, then proves "
        "the picks are right.","sz":30,"b":True,"c":BRICKL,"font":SERIF,"lh":1.2}])
hrule(s,0.92,5.2,11.5,NAVY2,1.2)
text(s,0.92,5.5,11.4,1.2,[
    {"t":"Think of it as a time machine for baseball decisions: drop in any "
        "date, say, July 4th, 1991, and it reconstructs who the smartest "
        "possible manager would have put on the field, judged by how much they "
        "actually helped score runs.","sz":15,"c":MIST,"font":SANS,"lh":1.3}])
pagenum(s,dark=True)


# ============================================================ 4 — BASEBALL 101
s=slide(PAPER)
kicker(s,0.92,0.7,"Baseball, briefly")
headline(s,"What a lineup actually is")
text(s,0.92,1.95,11.3,0.55,[{"t":"If baseball isn't your thing, here's "
    "everything you need to follow the rest of this deck.","sz":15,"c":GRAY,"font":SANS}])
hrule(s,0.92,2.6,11.5)
items=[("Nine players, nine jobs","Each team fields nine hitters, each playing "
        "a defensive position: catcher, the four infielders, three outfielders, "
        "and a designated hitter."),
       ("They bat in a set order","The nine hit in a fixed sequence, 1 through 9, "
        "that repeats all game. Better hitters usually bat earlier to get more turns."),
       ("The goal is simple","Score more runs than the other team. So the real "
        "question is: which nine players, in which order, score the most?")]
for i,(h,d) in enumerate(items):
    cy=2.9+i*1.25
    text(s,0.95,cy,0.6,0.6,[{"t":f"{i+1}","sz":26,"b":True,"c":BRICK,"font":SERIF}])
    text(s,1.7,cy,3.3,0.6,[{"t":h,"sz":17,"b":True,"c":INK,"font":SERIF}])
    text(s,5.1,cy,7.3,0.9,[{"t":d,"sz":13.5,"c":GRAY,"font":SANS,"lh":1.2}])
    if i<2: hrule(s,1.7,cy+1.05,10.7,HAIRL)
pagenum(s)


# ============================================================ 5 — WHY AVG ISN'T ENOUGH
s=slide(PAPER)
kicker(s,0.92,0.7,"Smarter statistics")
headline(s,"Why “batting average” isn't enough")
text(s,0.92,1.95,11.3,0.85,[{"t":"For a century, players were judged by batting "
    "average, hits divided by at-bats. But it treats every hit the same and "
    "ignores most of what wins games.","sz":15.5,"c":GRAY,"font":SANS,"lh":1.25}])
hrule(s,0.92,3.0,11.5)
flaws=[("A single = a home run?","Batting average counts a soft single exactly "
        "the same as a grand slam. Obviously they're not equal."),
       ("Walks are invisible","Draw a walk and reach base? Batting average "
        "ignores it entirely, yet a runner on base is a runner on base."),
       ("Bases & baserunning vanish","Stealing bases, taking the extra base on "
        "a hit, none of it shows up. Yet it directly creates runs.")]
for i,(h,d) in enumerate(flaws):
    cx=0.92+i*3.92; cy=3.3
    rect(s,cx,cy,3.7,2.7,CARD,line=HAIR,lw=1)
    text(s,cx+0.28,cy+0.25,3.2,0.9,[{"t":h,"sz":16,"b":True,"c":INK,"font":SERIF,"lh":1.1}])
    text(s,cx+0.28,cy+1.25,3.2,1.3,[{"t":d,"sz":13,"c":GRAY,"font":SANS,"lh":1.25}])
text(s,0.92,6.25,11.4,0.6,[{"t":"The fix: build stats that measure how much "
    "each action actually contributes to scoring. That's what the next slides "
    "explain.","sz":13.5,"c":BRICK,"font":SANS,"i":True}])
pagenum(s)


# ============================================================ 6 — wOBA (cornerstone)
s=slide(PAPER)
kicker(s,0.92,0.7,"The cornerstone stat")
headline(s,"wOBA: weighted on-base average")
hrule(s,0.92,1.85,11.5)
text(s,0.92,2.05,6.2,0.5,[{"t":"The question it answers","sz":12,"b":True,"c":BRICK,"font":SANS,"spc":1}])
text(s,0.92,2.4,6.2,1.0,[{"t":"“How much did everything this hitter did "
    "actually help the team score?”","sz":18,"c":INK,"font":SERIF,"i":True,"lh":1.2}])
text(s,0.92,3.5,6.2,0.5,[{"t":"How it works","sz":12,"b":True,"c":BRICK,"font":SANS,"spc":1}])
text(s,0.92,3.85,6.2,2.0,[{"t":"Every outcome, walk, single, double, triple, "
    "home run, is given a point value equal to the runs it really produces, "
    "measured across millions of plays. A home run is worth far more than a "
    "walk; a double more than a single. Add it all up and you get one number "
    "that captures a hitter's complete offensive value.","sz":13.5,"c":GRAY,"font":SANS,"lh":1.3}])
# right: the scale
rect(s,7.5,2.05,4.95,3.8,NAVY,rounded=False)
text(s,7.8,2.25,4.4,0.4,[{"t":"ON THE wOBA SCALE","sz":11,"b":True,"c":BRICKL,"font":SANS,"spc":1.5}])
scale=[(".320","League average","",MIST),
       (".370","All-Star caliber","",ICE),
       (".400","MVP-level season","",ICE),
       (".470","Historic / Bonds-tier","",BRICKL)]
yy=2.75
for v,l,_,c in scale:
    text(s,7.8,yy,1.3,0.5,[{"t":v,"sz":22,"b":True,"c":c,"font":SERIF}],anchor=MSO_ANCHOR.MIDDLE)
    text(s,9.2,yy,3.1,0.5,[{"t":l,"sz":13.5,"c":ICE,"font":SANS}],anchor=MSO_ANCHOR.MIDDLE)
    yy+=0.74
plain_box(s,0.92,6.05,11.5,0.95,"In plain terms",
    "Like a points system in fantasy football, a touchdown is worth more than "
    "a first down. wOBA gives each baseball outcome its fair point value, so one "
    "number ranks total offense.")
pagenum(s)


# ============================================================ 7 — wRC+ & ERAS
s=slide(PAPER)
kicker(s,0.92,0.7,"Comparing across time")
headline(s,"wRC+: putting every era on one scale")
hrule(s,0.92,1.85,11.5)
text(s,0.92,2.05,6.3,1.6,[
    {"t":"A .300 hitter in 1968 (a pitcher's era) was far more impressive than "
        "a .300 hitter in 2000 (a slugger's era). To compare players across 50 "
        "years, you must adjust for the times.","sz":14,"c":GRAY,"font":SANS,"lh":1.3,"sa":8},
    {"t":"wRC+ does exactly that. It sets the league average to 100 every year "
        "and measures each player against his own era and ballpark.","sz":14,"c":GRAY,"font":SANS,"lh":1.3}])
# scale chips
rect(s,7.0,2.05,5.45,2.5,TINT)
text(s,7.3,2.25,4.9,0.4,[{"t":"READING wRC+","sz":11,"b":True,"c":BRICK,"font":SANS,"spc":1.5}])
for i,(v,l) in enumerate([("100","exactly league average"),
                          ("130","30% better than average"),
                          ("160","superstar season"),
                          ("90","10% below average")]):
    yy=2.7+i*0.42
    text(s,7.3,yy,1.2,0.4,[{"t":v,"sz":16,"b":True,"c":INK,"font":SERIF}],anchor=MSO_ANCHOR.MIDDLE)
    text(s,8.6,yy,3.7,0.4,[{"t":l,"sz":13,"c":GRAY,"font":SANS}],anchor=MSO_ANCHOR.MIDDLE)
plain_box(s,0.92,4.85,11.5,1.05,"The analogy: grading on a curve",
    "It's like a test score curved to the class. 100 is the class average that "
    "year; 160 means you scored well above your peers. Curving every season "
    "separately lets a 1976 hitter and a 2025 hitter be compared fairly.")
text(s,0.92,6.15,11.4,0.6,[{"t":"This “curve everyone against their own season” "
    "idea (statisticians call it standardizing) is used for every stat in the "
    "model, it's what makes 50-year comparisons honest.","sz":12.5,"c":GRAY,"font":SANS,"i":True,"lh":1.2}])
pagenum(s)


# ============================================================ 8 — POWER / PATIENCE / LEGS
s=slide(PAPER)
kicker(s,0.92,0.7,"Three more pieces")
headline(s,"Power, patience, and legs")
text(s,0.92,1.95,11.3,0.5,[{"t":"wOBA and wRC+ capture overall value. Three "
    "more stats isolate specific skills the model rewards.","sz":15,"c":GRAY,"font":SANS}])
hrule(s,0.92,2.55,11.5)
trio=[("ISO","Power","Isolated Power strips out singles and measures only "
       "extra bases. It answers: how much raw thump does this hitter have? "
       "(.250+ is serious power.)"),
      ("BB% − K%","Patience","Walk rate minus strikeout rate. Walks reach base "
       "for free; strikeouts are wasted at-bats. A positive number means a "
       "disciplined, tough-to-fool hitter."),
      ("BsR","Legs","Baserunning Runs, value added after reaching base: "
       "steals, taking the extra base, smart reads. Most stats ignore this "
       "entirely; the model doesn't.")]
for i,(n,cat,d) in enumerate(trio):
    cy=2.85+i*1.25
    text(s,0.95,cy,2.2,0.6,[{"t":n,"sz":21,"b":True,"c":INK,"font":SERIF}],anchor=MSO_ANCHOR.MIDDLE)
    text(s,3.25,cy,1.7,0.6,[{"t":cat,"sz":13,"b":True,"c":BRICK,"font":SANS,"spc":1}],anchor=MSO_ANCHOR.MIDDLE)
    text(s,5.0,cy,7.4,0.9,[{"t":d,"sz":13,"c":GRAY,"font":SANS,"lh":1.2}],anchor=MSO_ANCHOR.MIDDLE)
    if i<2: hrule(s,0.95,cy+1.05,11.45,HAIRL)
pagenum(s)


# ============================================================ 9 — THE COMPOSITE
s=slide(NAVY)
kicker(s,0.92,0.7,"Five into one",c=BRICKL)
headline(s,"Combining five stats into one score",c=ICE)
text(s,0.92,1.95,11.3,0.55,[{"t":"Each stat sees one angle. The model blends "
    "all five into a single ranking number called the composite.","sz":15,"c":MIST,"font":SANS}])
hrule(s,0.92,2.6,11.5,NAVY2,1.2)
# weight chips
ws=[("wOBA","30%"),("wRC+","25%"),("ISO","15%"),("BB%−K%","15%"),("BsR","15%")]
for i,(n,w) in enumerate(ws):
    cx=0.92+i*2.32
    rect(s,cx,2.95,2.1,1.2,NAVY2,rounded=False)
    text(s,cx,3.1,2.1,0.5,[{"t":n,"sz":16,"b":True,"c":ICE,"font":SERIF}],align=PP_ALIGN.CENTER)
    text(s,cx,3.6,2.1,0.45,[{"t":w,"sz":18,"b":True,"c":BRICKL,"font":SANS}],align=PP_ALIGN.CENTER)
plain_box_dark_y=4.55
rect(s,0.92,4.55,11.5,1.05,NAVY2)
rect(s,0.92,4.55,0.06,1.05,BRICK)
text(s,1.22,4.7,11.0,0.3,[{"t":"THE ANALOGY: A CREDIT SCORE","sz":10.5,"b":True,"c":BRICKL,"font":SANS,"spc":1.5}])
text(s,1.22,5.04,11.0,0.5,[{"t":"Your credit score blends income, debt, and "
    "payment history into one number. The composite blends five baseball skills "
    "into one, so players can be ranked head-to-head.","sz":13.5,"c":ICE,"font":SANS,"i":True,"lh":1.2}])
text(s,0.92,5.85,11.4,0.9,[{"t":"The weights (how much each stat counts) were "
    "later stress-tested by an automated experiment, more on that near the "
    "end, including why trying to “improve” them mostly failed.","sz":13,"c":MIST,"font":SANS,"lh":1.25}])
pagenum(s,dark=True)


# ====================================================== BEHIND THE BUILD (divider)
s=slide(NAVY)
rect(s,0.92,0.92,3.0,0.02,BRICK)
text(s,0.92,1.05,9,0.4,[{"t":"PART TWO","sz":12,"b":True,"c":BRICKL,"font":SANS,"spc":3}])
text(s,0.88,2.7,11.4,1.6,[
    {"t":"Behind the build","sz":52,"b":True,"c":ICE,"font":SERIF,"sa":6},
    {"t":"The tools, the data, and the pipeline that turned an idea into 50 "
        "years of working analytics.","sz":18,"c":MIST,"font":SERIF,"i":True,"lh":1.25}])
hrule(s,0.92,5.0,11.5,NAVY2,1.2)
text(s,0.92,5.25,11.4,1.3,[{"t":"None of this came out of a box. Every number "
    "in this project was downloaded from public archives, parsed from raw "
    "files, and computed from scratch in code. Here's exactly how.","sz":15,
    "c":MIST,"font":SANS,"lh":1.3}])
pagenum(s,dark=True)


# ====================================================== THE TOOLKIT
s=slide(PAPER)
kicker(s,0.92,0.7,"Behind the build")
headline(s,"The toolkit")
text(s,0.92,1.95,11.3,0.55,[{"t":"Four programs handled the entire project, "
    "from raw downloads to the final dashboard.","sz":15,"c":GRAY,"font":SANS}])
hrule(s,0.92,2.55,11.5)
tools=[("R and RStudio","R is a programming language for data and statistics, "
        "and RStudio is the application I wrote it in. All of the math behind "
        "the rankings and lineups lives in about a dozen R scripts here."),
       ("Terminal","The Mac command line. I used it to download the season "
        "data archives, run the file-parsing program, and set up the job that "
        "refreshes the 2026 lineup each morning."),
       ("Chadwick","A free program that converts Retrosheet's raw game files "
        "into clean tables a computer can read. I installed it through Terminal. "
        "The play-by-play is unusable without it."),
       ("Git","Version control. It saved a snapshot of the project after every "
        "change, so when one experiment crashed and wiped the database, I "
        "restored all 327 files in seconds.")]
for i,(n,d) in enumerate(tools):
    cx=0.92+(i%2)*6.0; cy=2.85+(i//2)*1.95
    rect(s,cx,cy,5.7,1.72,CARD,line=HAIR,lw=1)
    text(s,cx+0.3,cy+0.22,5.1,0.45,[{"t":n,"sz":17,"b":True,"c":INK,"font":SERIF}])
    text(s,cx+0.3,cy+0.72,5.15,0.9,[{"t":d,"sz":12,"c":GRAY,"font":SANS,"lh":1.22}])
pagenum(s)


# ====================================================== THE DATA SOURCES
s=slide(PAPER)
kicker(s,0.92,0.7,"Behind the build")
headline(s,"Where the data came from")
text(s,0.92,1.95,11.3,0.85,[{"t":"I used four sources, all free, public, and "
    "legal. I avoided Baseball-Reference on purpose, because scraping its data "
    "violates the site's terms of service.","sz":15,"c":GRAY,"font":SANS,"lh":1.25}])
hrule(s,0.92,3.05,11.5)
src=[("Retrosheet","Play-by-play records for every game back to 1916. I "
      "downloaded one file per season and parsed them into 9.5 million rows."),
     ("Lahman Database","A long-trusted archive of season stats for every "
      "player in history. It served as the backbone reference table."),
     ("FanGraphs","The industry-standard analytics site. I used its run-value "
      "weights, and checked my numbers against its published figures."),
     ("MLB Stats API","The league's own live data feed. It powers the 2026 "
      "lineup that updates with current numbers every morning.")]
for i,(n,d) in enumerate(src):
    cy=3.3+i*0.85
    text(s,0.95,cy,2.6,0.7,[{"t":n,"sz":16,"b":True,"c":BRICK,"font":SERIF}],anchor=MSO_ANCHOR.MIDDLE)
    text(s,3.7,cy,8.7,0.7,[{"t":d,"sz":13,"c":GRAY,"font":SANS,"lh":1.18}],anchor=MSO_ANCHOR.MIDDLE)
    if i<3: hrule(s,0.95,cy+0.78,11.45,HAIRL)
pagenum(s)


# ====================================================== THE PIPELINE
s=slide(NAVY)
kicker(s,0.92,0.7,"Behind the build",c=BRICKL)
headline(s,"From raw files to a finished lineup",c=ICE)
text(s,0.92,1.9,11.3,0.5,[{"t":"Every piece of data moves through the same six "
    "steps, start to finish.","sz":14,"c":MIST,"font":SANS}])
hrule(s,0.92,2.5,11.5,NAVY2,1.2)
pipe=[("Download","I pull 50 seasons of raw game files from the archives."),
      ("Parse","Chadwick converts those files into 9.5 million rows of plays."),
      ("Store","Everything is saved in a fast format so it never rebuilds."),
      ("Compute","R calculates every stat as of every date, with no peeking ahead."),
      ("Optimize","The best nine and the batting order are solved for each day."),
      ("Publish","Results feed 327 files, the dashboard, and the daily update.")]
for i,(h,d) in enumerate(pipe):
    cy=2.8+i*0.66
    text(s,0.95,cy,0.55,0.55,[{"t":f"{i+1}","sz":18,"b":True,"c":BRICKL,"font":SERIF}],anchor=MSO_ANCHOR.MIDDLE)
    text(s,1.6,cy,2.4,0.55,[{"t":h,"sz":15,"b":True,"c":ICE,"font":SERIF}],anchor=MSO_ANCHOR.MIDDLE)
    text(s,4.1,cy,8.3,0.55,[{"t":d,"sz":13.5,"c":MIST,"font":SANS}],anchor=MSO_ANCHOR.MIDDLE)
    if i<5: hrule(s,0.95,cy+0.62,11.45,NAVY2,0.75)
pagenum(s,dark=True)


# ============================================================ 10 — NO LOOK-AHEAD
s=slide(PAPER)
kicker(s,0.92,0.7,"The golden rule")
headline(s,"No peeking at the future")
text(s,0.92,1.95,11.3,1.0,[{"t":"The hardest part of doing this honestly: when "
    "the model picks a lineup for June 14th, it may only use games played "
    "through June 13th. Never the future.","sz":15.5,"c":GRAY,"font":SANS,"lh":1.3}])
hrule(s,0.92,3.05,11.5)
text(s,0.92,3.3,5.7,2.4,[
    {"t":"Why it matters","sz":12,"b":True,"c":BRICK,"font":SANS,"spc":1,"sa":6},
    {"t":"It would be easy, and meaningless, to pick great players using "
        "stats from the full season we already know. That's cheating with "
        "hindsight.","sz":13.5,"c":GRAY,"font":SANS,"lh":1.3,"sa":8},
    {"t":"Real value comes from deciding with only what was knowable at the "
        "time, exactly the position a real manager is in.","sz":13.5,"c":GRAY,"font":SANS,"lh":1.3}])
plain_box(s,6.9,3.3,5.5,2.4,"The analogy: a weather forecast",
    "Predicting tomorrow using only today's data is a real forecast. Peeking at "
    "tomorrow's actual weather first isn't forecasting, it's just copying the "
    "answer. The model always forecasts, never copies. (We later proved this "
    "with zero leakage.)")
pagenum(s)


# ============================================================ 11 — THE OPTIMIZER
s=slide(PAPER)
kicker(s,0.92,0.7,"Building the lineup")
headline(s,"You can't just grab the nine best hitters")
text(s,0.92,1.95,11.3,0.95,[{"t":"If you simply took the top nine names, you "
    "might end up with five shortstops and no catcher. A real lineup needs one "
    "player at each position.","sz":15.5,"c":GRAY,"font":SANS,"lh":1.3}])
hrule(s,0.92,3.0,11.5)
text(s,0.92,3.25,5.7,2.3,[
    {"t":"The solution","sz":12,"b":True,"c":BRICK,"font":SANS,"spc":1,"sa":6},
    {"t":"The engine solves a classic matching problem: assign one player to "
        "each of the nine positions so the total value is as high as possible.","sz":13.5,"c":GRAY,"font":SANS,"lh":1.3,"sa":8},
    {"t":"It uses a proven method (the “Hungarian algorithm”) that checks the "
        "trade-offs and guarantees the single best combination, not just a "
        "good guess.","sz":13.5,"c":GRAY,"font":SANS,"lh":1.3}])
plain_box(s,6.9,3.25,5.5,2.3,"The analogy: a seating chart",
    "Like seating wedding guests so everyone's at the right table and overall "
    "happiness is highest, you can't just put your favorite people anywhere. "
    "The math finds the arrangement that works best as a whole.")
pagenum(s)


# ============================================================ 12 — BATTING ORDER
s=slide(PAPER)
kicker(s,0.92,0.7,"Building the lineup")
headline(s,"Then: who bats where?")
text(s,0.92,1.95,11.3,0.55,[{"t":"Picking the nine is half the job. The order "
    "they hit in matters too, and follows real strategy.","sz":15,"c":GRAY,"font":SANS}])
hrule(s,0.92,2.55,11.5)
order=[("1–2","Set the table","Get-on-base specialists who create chances for "
        "the big bats behind them."),
       ("3–4–5","The heart","Your best and most powerful hitters, positioned to "
        "drive runners home."),
       ("6–9","The tail","Solid hitters in descending order, with a sneaky "
        "on-base type at the bottom to turn the lineup over.")]
for i,(slot,h,d) in enumerate(order):
    cy=2.85+i*1.25
    text(s,0.95,cy,1.5,0.6,[{"t":slot,"sz":20,"b":True,"c":BRICK,"font":SERIF}],anchor=MSO_ANCHOR.MIDDLE)
    text(s,2.7,cy,2.7,0.6,[{"t":h,"sz":17,"b":True,"c":INK,"font":SERIF}],anchor=MSO_ANCHOR.MIDDLE)
    text(s,5.5,cy,6.9,0.9,[{"t":d,"sz":13.5,"c":GRAY,"font":SANS,"lh":1.2}],anchor=MSO_ANCHOR.MIDDLE)
    if i<2: hrule(s,0.95,cy+1.05,11.45,HAIRL)
pagenum(s)


# ====================================================== HOW IT WORKS IN CODE (dark)
s=slide(NAVY)
kicker(s,0.92,0.7,"Under the hood",c=BRICKL)
headline(s,"What it looks like in code",c=ICE,y=1.0)
text(s,0.92,1.78,11.3,0.5,[{"t":"Two real commands. The first builds the whole "
    "thing; the second pulls one day's lineup back out.","sz":13.5,"c":MIST,"font":SANS}])
# Terminal block (left)
code_block(s,0.92,2.45,5.55,2.0,"Terminal",[
    ("# build 50 years of lineups",CODEGRAY),
    ("$ Rscript main.R",ICE),
    ("",ICE),
    ("# how many were produced?",CODEGRAY),
    ("$ ls out/lineups/*.csv | wc -l",ICE),
    ("327",CODEGREEN)])
# R block (right)
code_block(s,6.85,2.45,5.6,2.0,"RStudio  ·  R",[
    ("library(dplyr); library(readr)",CODEBLUE),
    ('read_csv("lineups_2001-07.csv") |>',ICE),
    ('  filter(asof_date ==',ICE),
    ('         "2001-07-15") |>',ICE),
    ("  select(position, player_name,",ICE),
    ("         wOBA, wRC_plus)",ICE)])
# the output it returns
code_block(s,0.92,4.65,11.53,2.05,"Output",[
    ("  position   player_name     wOBA   wRC+",CODEGRAY),
    ("  3B         Chipper Jones   .398    171",CODEGREEN),
    ("  LF         Luis Gonzalez   .433    209     ...and six more,",CODEGREEN),
    ("  DH         Jason Giambi    .389    160     one per position",CODEGREEN)])
pagenum(s,dark=True)


# ============================================================ 13 — SAMPLE OUTPUT (dark)
s=slide(NAVY)
kicker(s,0.92,0.7,"See it in action",c=BRICKL)
headline(s,"Today's optimal lineup",c=ICE,y=1.0)
text(s,0.92,1.8,11.3,0.5,[{"t":"The best nine in baseball right now (June 3, "
    "2026), in batting order, with each player's wOBA and wRC+.","sz":13.5,"c":MIST,"font":SANS}])
hrule(s,0.92,2.4,11.5,NAVY2,1.2)
for cx,w,t in [(0.95,0.7,"#"),(1.7,1.3,"POS"),(3.0,5.2,"PLAYER"),(8.4,2.0,"wOBA"),(10.6,1.9,"wRC+")]:
    text(s,cx,2.55,w,0.4,[{"t":t,"sz":11,"b":True,"c":BRICKL,"font":SANS,"spc":1}],anchor=MSO_ANCHOR.MIDDLE)
rows=[("1","C","Ryan Jeffers",".405","164"),("2","DH","Yordan Alvarez",".436","185"),
      ("3","LF","JJ Bleday",".422","175"),("4","1B","Ben Rice",".432","183"),
      ("5","SS","CJ Abrams",".389","152"),("6","CF","Mike Trout",".385","149"),
      ("7","3B","Junior Caminero",".378","145"),("8","2B","Xavier Edwards",".376","143"),
      ("9","RF","Carlos Cortes",".395","156")]
y=3.0
for n,pos,name,woba,wrc in rows:
    text(s,0.95,y,0.7,0.4,[{"t":n,"sz":15,"b":True,"c":BRICKL,"font":SERIF}],anchor=MSO_ANCHOR.MIDDLE)
    text(s,1.7,y,1.3,0.4,[{"t":pos,"sz":12,"b":True,"c":MIST,"font":SANS}],anchor=MSO_ANCHOR.MIDDLE)
    text(s,3.0,y,5.2,0.4,[{"t":name,"sz":14.5,"c":ICE,"font":SANS}],anchor=MSO_ANCHOR.MIDDLE)
    text(s,8.4,y,2.0,0.4,[{"t":woba,"sz":14,"c":ICE,"font":SANS}],anchor=MSO_ANCHOR.MIDDLE)
    text(s,10.6,y,1.9,0.4,[{"t":wrc,"sz":14,"c":ICE,"font":SANS}],anchor=MSO_ANCHOR.MIDDLE)
    hrule(s,0.95,y+0.42,11.5,NAVY2,0.75); y+=0.43
pagenum(s,dark=True)


# ============================================================ 14 — ADVANCED LAYER
s=slide(PAPER)
kicker(s,0.92,0.7,"Going deeper")
headline(s,"Six more advanced stats")
text(s,0.92,1.95,11.3,0.55,[{"t":"On top of the core five, the engine computes "
    "six advanced metrics, each one explained in a phrase.","sz":15,"c":GRAY,"font":SANS}])
hrule(s,0.92,2.55,11.5)
adv=[("wRAA","Runs a hitter added above an average player."),
     ("wRC","Total runs a hitter created, start to finish."),
     ("Off","Overall offensive value, hitting plus baserunning."),
     ("OPS+","A quick all-in-one, curved to the league (100 = avg)."),
     ("GPA","A cleaner version of the classic OPS measure."),
     ("WPA","How much each at-bat shifted the team's odds of winning.")]
for i,(n,d) in enumerate(adv):
    cx=0.92+(i%2)*6.0; cy=2.85+(i//2)*1.25
    rect(s,cx,cy,5.7,1.05,CARD,line=HAIR,lw=1)
    text(s,cx+0.28,cy,1.7,1.05,[{"t":n,"sz":19,"b":True,"c":BRICK,"font":SERIF}],anchor=MSO_ANCHOR.MIDDLE)
    text(s,cx+2.0,cy,3.5,1.05,[{"t":d,"sz":13,"c":GRAY,"font":SANS,"lh":1.2}],anchor=MSO_ANCHOR.MIDDLE)
pagenum(s)


# ============================================================ 15 — WHY VALIDATE
s=slide(NAVY)
kicker(s,0.92,0.9,"Proving it works",c=BRICKL)
text(s,0.9,1.7,11.6,2.2,[
    {"t":"A model that sounds clever is worthless until you prove it.","sz":30,
     "b":True,"c":ICE,"font":SERIF,"lh":1.2,"sa":12},
    {"t":"So the engine was put through 13 tests across two questions:","sz":18,
     "c":MIST,"font":SANS,"sa":4}])
rect(s,0.92,4.0,5.65,1.7,NAVY2); rect(s,0.92,4.0,0.06,1.7,BRICK)
text(s,1.2,4.2,5.1,1.3,[{"t":"1 · Is it accurate?","sz":17,"b":True,"c":ICE,"font":SERIF,"sa":5},
    {"t":"Do its numbers match the industry standard (FanGraphs), the source "
        "professionals trust?","sz":13,"c":MIST,"font":SANS,"lh":1.25}])
rect(s,6.8,4.0,5.6,1.7,NAVY2); rect(s,6.8,4.0,0.06,1.7,BRICK)
text(s,7.08,4.2,5.0,1.3,[{"t":"2 · Does it predict?","sz":17,"b":True,"c":ICE,"font":SERIF,"sa":5},
    {"t":"Does it actually forecast future performance, or just describe the "
        "past after the fact?","sz":13,"c":MIST,"font":SANS,"lh":1.25}])
text(s,0.92,6.1,11.4,0.6,[{"t":"The second question is the hard one. Many models "
    "look smart and predict nothing.","sz":13.5,"c":MIST,"font":SANS,"i":True}])
pagenum(s,dark=True)


# ============================================================ 16 — VALIDATION CHART
s=slide(PAPER)
kicker(s,0.92,0.7,"Proving it works")
headline(s,"It agrees with the experts")
text(s,0.92,1.95,11.3,0.55,[{"t":"“Correlation” runs 0 to 1, how closely two "
    "things move together. Above ~0.7 is strong; baseball's future is noisy, so "
    "even 0.44 is genuinely good.","sz":14,"c":GRAY,"font":SANS,"lh":1.2}])
cd=CategoryChartData()
cd.categories=["WPA vs FanGraphs","Value vs WAR","Quality of contact",
               "Year-to-year","Within-season","Predicts the future"]
cd.add_series("Correlation (0 to 1)",(0.82,0.76,0.66,0.55,0.47,0.44))
gf=s.shapes.add_chart(XL_CHART_TYPE.BAR_CLUSTERED,Inches(0.92),Inches(2.75),
                      Inches(8.2),Inches(4.0),cd)
ch=gf.chart; ch.has_legend=False; ch.has_title=False
pl=ch.plots[0]; pl.has_data_labels=True
pl.data_labels.number_format='0.00'; pl.data_labels.number_format_is_linked=False
pl.data_labels.font.size=Pt(12); pl.data_labels.font.bold=True
pl.data_labels.font.color.rgb=INK; pl.data_labels.font.name=SANS
pl.data_labels.position=XL_LABEL_POSITION.OUTSIDE_END
ser=pl.series[0]; ser.format.fill.solid(); ser.format.fill.fore_color.rgb=NAVY
ca=ch.category_axis; ca.tick_labels.font.size=Pt(12); ca.tick_labels.font.name=SANS
ca.tick_labels.font.color.rgb=INK; ca.format.line.color.rgb=HAIR
va=ch.value_axis; va.minimum_scale=0; va.maximum_scale=1.0
va.major_gridlines.format.line.color.rgb=HAIRL
va.tick_labels.font.size=Pt(10); va.tick_labels.font.color.rgb=GRAY
va.format.line.fill.background()
rect(s,9.4,2.75,3.0,4.0,NAVY)
text(s,9.65,2.95,2.6,3.6,[
    {"t":"13 / 13","sz":34,"b":True,"c":ICE,"font":SERIF,"sa":2},
    {"t":"tests passed","sz":13,"c":MIST,"font":SANS,"sa":12},
    {"t":"Including the integrity check: zero future data ever leaked into a "
        "pick. The model never cheats.","sz":13,"c":ICE,"font":SANS,"lh":1.3}])
pagenum(s)


# ============================================================ 17 — WHAT IS AUTORESEARCH
s=slide(PAPER)
kicker(s,0.92,0.7,"The experiment")
headline(s,"Can a computer improve the model itself?")
text(s,0.92,1.95,11.3,0.9,[{"t":"With everything working, we tried one more "
    "thing: an automated experiment loop (“autoresearch”) to search for a "
    "better set of stats than the original five.","sz":15.5,"c":GRAY,"font":SANS,"lh":1.3}])
hrule(s,0.92,3.05,11.5)
loop=[("CHANGE","Adjust one ingredient, say, swap or reweight a stat."),
      ("TEST","Score the new version on 300 real days it hasn't seen."),
      ("COMPARE","Did it beat the previous best? Keep it or throw it out."),
      ("REPEAT","Do it again. And again. Let evidence decide.")]
for i,(h,d) in enumerate(loop):
    cy=3.3+i*0.85
    text(s,0.95,cy,2.0,0.6,[{"t":h,"sz":15,"b":True,"c":BRICK,"font":SANS,"spc":1}],anchor=MSO_ANCHOR.MIDDLE)
    text(s,3.1,cy,9.3,0.6,[{"t":d,"sz":13.5,"c":GRAY,"font":SANS}],anchor=MSO_ANCHOR.MIDDLE)
    if i<3: hrule(s,0.95,cy+0.72,11.45,HAIRL)
text(s,0.92,6.85,11,0.3,[{"t":"It's the scientific method, automated, and "
    "designed to stop you from fooling yourself.","sz":12.5,"c":GRAY,"font":SANS,"i":True}])
pagenum(s)


# ============================================================ 18 — RESULT (dark + chart)
s=slide(NAVY)
kicker(s,0.92,0.7,"The honest result",c=BRICKL)
headline(s,"It barely moved, and that is the finding",c=ICE)
text(s,0.92,1.9,11.3,0.5,[{"t":"Nine experiments. The “best” new recipe beat the "
    "original by 0.8 points out of 100, basically a rounding error.","sz":14,"c":MIST,"font":SANS}])
cd=CategoryChartData()
cd.categories=["Original (5)","7 stats","3 stats","2 stats","Best found"]
cd.add_series("Score out of 100",(62.88,63.01,63.67,63.64,63.71))
gf=s.shapes.add_chart(XL_CHART_TYPE.COLUMN_CLUSTERED,Inches(0.92),Inches(2.55),
                      Inches(7.3),Inches(4.2),cd)
ch=gf.chart; ch.has_legend=False; ch.has_title=False
pl=ch.plots[0]; pl.has_data_labels=True; pl.gap_width=55
pl.data_labels.number_format='0.0'; pl.data_labels.number_format_is_linked=False
pl.data_labels.font.size=Pt(12); pl.data_labels.font.bold=True
pl.data_labels.font.color.rgb=ICE; pl.data_labels.font.name=SANS
pl.data_labels.position=XL_LABEL_POSITION.OUTSIDE_END
ser=pl.series[0]; ser.format.fill.solid(); ser.format.fill.fore_color.rgb=NAVY2
ser.points[4].format.fill.solid(); ser.points[4].format.fill.fore_color.rgb=BRICK
ca=ch.category_axis; ca.tick_labels.font.size=Pt(11); ca.tick_labels.font.color.rgb=MIST
ca.tick_labels.font.name=SANS; ca.format.line.color.rgb=NAVY2
va=ch.value_axis; va.minimum_scale=61.5; va.maximum_scale=64.5
va.major_gridlines.format.line.color.rgb=NAVY2
va.tick_labels.font.size=Pt(10); va.tick_labels.font.color.rgb=MIST
va.format.line.fill.background()
rect(s,8.6,2.55,3.85,4.2,NAVY2); rect(s,8.6,2.55,0.06,4.2,BRICK)
text(s,8.9,2.75,3.35,3.85,[
    {"t":"What happened","sz":15,"b":True,"c":BRICKL,"font":SERIF,"sa":7},
    {"t":"Fewer, simpler stats edged ahead, but the gain was noise.","sz":13,"c":ICE,"font":SANS,"lh":1.2,"sa":8},
    {"t":"Worse, the final update crashed and wiped the database mid-run "
        "(safely restored).","sz":13,"c":ICE,"font":SANS,"lh":1.2,"sa":8},
    {"t":"The optimization never shipped. By its own goal, it failed.","sz":13,
     "b":True,"c":ICE,"font":SANS,"lh":1.2}])
pagenum(s,dark=True)


# ====================================================== HOW AUTORESEARCH RELATES TO CLAUDE
s=slide(PAPER)
kicker(s,0.92,0.7,"Under the hood")
headline(s,"Where Claude fits, and what it cost")
text(s,0.92,1.95,11.3,0.85,[{"t":"Autoresearch is a method from Anthropic, the "
    "company behind the AI assistant Claude. The work split into two parts, and "
    "only one of them cost money.","sz":15,"c":GRAY,"font":SANS,"lh":1.25}])
hrule(s,0.92,3.05,11.5)
# left: the AI-driven part (paid)
rect(s,0.95,3.25,5.5,3.0,TINT); rect(s,0.95,3.25,0.06,3.0,BRICK)
text(s,1.25,3.45,5.0,0.4,[{"t":"DRIVING THE LOOP, PAID","sz":11,"b":True,"c":BRICK,"font":SANS,"spc":1.5}])
text(s,1.25,3.85,5.0,2.3,[
    {"t":"Claude ran the experiment loop: forming each hypothesis, editing the "
        "settings, and deciding what to keep. This used a Claude Console API "
        "key, the paid account where you buy access.","sz":13,"c":INK,"font":SANS,"lh":1.28,"sa":8},
    {"t":"It bills per word the model reads and writes, so the nine experiments "
        "did cost a few dollars of API usage.","sz":13,"c":INK,"font":SANS,"lh":1.28}])
# right: the grading part (free)
text(s,6.9,3.25,5.5,0.4,[{"t":"GRADING THE RESULTS, FREE","sz":11,"b":True,"c":GREEN,"font":SANS,"spc":1.5}])
text(s,6.9,3.65,5.5,2.6,[
    {"t":"The scoring itself did not use the AI. A short R script graded every "
        "lineup against what the players actually did on the field.","sz":13,
        "c":GRAY,"font":SANS,"lh":1.28,"sa":8},
    {"t":"That ran on the laptop for free, and produced an exact number anyone "
        "can re-check, rather than an AI's opinion.","sz":13,"c":GRAY,"font":SANS,"lh":1.28}])
text(s,0.92,6.45,11.4,0.5,[{"t":"Bottom line: a few dollars of Claude API usage "
    "to run the experiments, with the grading itself done for free in R.","sz":13,
    "c":BRICK,"font":SANS,"i":True}])
pagenum(s)


# ====================================================== THE POINT OF IT
s=slide(NAVY)
kicker(s,0.92,0.7,"Under the hood",c=BRICKL)
headline(s,"So what was the point?",c=ICE)
text(s,0.92,1.95,11.3,0.55,[{"t":"If it cost a little and changed almost "
    "nothing, why do it at all? Three real reasons.","sz":15,"c":MIST,"font":SANS}])
hrule(s,0.92,2.55,11.5,NAVY2,1.2)
pts=[("To test a real question","Could a different mix of stats beat the "
      "original five? The only honest way to know is to try it and measure, "
      "not to guess."),
     ("To avoid fooling yourself","The loop forces every change to prove itself "
      "on data it has never seen. That discipline is the whole value, even when "
      "the answer is no."),
     ("To know when to stop","A confirmed “no improvement” is a real result. It "
      "says the model was already sound, so effort belongs elsewhere, like "
      "adding defense.")]
for i,(h,d) in enumerate(pts):
    cy=2.85+i*1.25
    text(s,0.95,cy,0.7,0.6,[{"t":f"{i+1}","sz":26,"b":True,"c":BRICKL,"font":SERIF}],anchor=MSO_ANCHOR.MIDDLE)
    text(s,1.8,cy,3.1,0.7,[{"t":h,"sz":16,"b":True,"c":ICE,"font":SERIF}],anchor=MSO_ANCHOR.MIDDLE)
    text(s,5.0,cy,7.4,0.9,[{"t":d,"sz":13,"c":MIST,"font":SANS,"lh":1.22}],anchor=MSO_ANCHOR.MIDDLE)
    if i<2: hrule(s,0.95,cy+1.05,11.45,NAVY2,0.75)
pagenum(s,dark=True)


# ============================================================ 19 — LESSONS
s=slide(PAPER)
kicker(s,0.92,0.7,"Why failure was useful")
headline(s,"A “failed” experiment that paid off")
hrule(s,0.92,1.95,11.5)
lessons=[("The model was already good","The original five stats weren't the "
          "weak link, now proven, not just assumed."),
         ("More isn't better","Seven overlapping stats added nothing; they all "
          "measured the same thing in different clothes."),
         ("Test before you ship","The crash came from changing one part without "
          "checking what depended on it, a universal lesson."),
         ("Know when to stop","Chasing a 0.8-point flicker is chasing noise. "
          "Discipline is refusing to.")]
for i,(h,d) in enumerate(lessons):
    cx=0.92+(i%2)*6.0; cy=2.3+(i//2)*2.05
    rect(s,cx,cy,5.7,1.8,CARD,line=HAIR,lw=1)
    text(s,cx+0.3,cy+0.24,0.8,0.6,[{"t":f"{i+1:02d}","sz":24,"b":True,"c":BRICK,"font":SERIF}])
    text(s,cx+1.15,cy+0.27,4.3,0.6,[{"t":h,"sz":16.5,"b":True,"c":INK,"font":SERIF,"lh":1.05}])
    text(s,cx+1.15,cy+1.0,4.3,0.7,[{"t":d,"sz":12.5,"c":GRAY,"font":SANS,"lh":1.2}])
pagenum(s)


# ============================================================ 20 — IDEAS
s=slide(PAPER)
kicker(s,0.92,0.7,"The road ahead")
headline(s,"Where automation can actually win")
text(s,0.92,1.95,11.3,0.5,[{"t":"The lesson points to bigger, untested "
    "questions, where real gains may still hide.","sz":15,"c":GRAY,"font":SANS}])
hrule(s,0.92,2.5,11.5)
ideas=[("Add defense","Right now it's all hitting. Folding in fielding could "
        "change the lineups meaningfully.","HIGH"),
       ("Position-specific weights","Maybe shortstops should value defense; "
        "designated hitters pure power.","HIGH"),
       ("How fast to react","Tune how much recent hot/cold streaks override the "
        "season-long picture.","MEDIUM"),
       ("Matchup awareness","Adjust for the specific pitcher a hitter faces "
        "that day.","MEDIUM")]
for i,(h,d,tag) in enumerate(ideas):
    cx=0.92+(i%2)*6.0; cy=2.8+(i//2)*1.7
    rect(s,cx,cy,5.7,1.5,CARD,line=HAIR,lw=1)
    text(s,cx+0.3,cy+0.22,4.0,0.5,[{"t":h,"sz":16.5,"b":True,"c":INK,"font":SERIF}])
    tc=BRICK if tag=="HIGH" else GOLD
    text(s,cx+4.2,cy+0.24,1.3,0.35,[{"t":tag,"sz":10,"b":True,"c":tc,"font":SANS,"spc":1}],align=PP_ALIGN.RIGHT)
    text(s,cx+0.3,cy+0.72,5.1,0.65,[{"t":d,"sz":13,"c":GRAY,"font":SANS,"lh":1.2}])
pagenum(s)


# ============================================================ 21 — CLOSE (dark)
s=slide(NAVY)
rect(s,0.92,0.92,3.0,0.02,BRICK)
text(s,0.92,1.05,8,0.4,[{"t":"IN SUMMARY","sz":12,"b":True,"c":BRICKL,"font":SANS,"spc":3}])
text(s,0.88,1.7,11.4,1.0,[{"t":"What was built","sz":44,"b":True,"c":ICE,"font":SERIF}])
pts=["A system that picks the best MLB lineup for any day in 50 years.",
     "Built on stats that measure what actually scores runs, explained simply.",
     "Validated 13 ways, including a proof it never cheats with hindsight.",
     "A live 2026 version that updates itself every day.",
     "And the judgment to tell a real improvement from random noise."]
yy=3.05
for p in pts:
    text(s,1.0,yy,0.4,0.5,[{"t":"–","sz":16,"b":True,"c":BRICKL,"font":SANS}])
    text(s,1.5,yy,10.9,0.5,[{"t":p,"sz":16,"c":ICE,"font":SANS,"lh":1.1}])
    yy+=0.66
hrule(s,0.92,6.6,11.5,NAVY2,1.2)
text(s,0.92,6.75,11.5,0.5,[{"t":"Built from scratch. Stress-tested. Honestly "
    "assessed.","sz":14,"i":True,"c":MIST,"font":SERIF}])

prs.save("presentation/Diamond_Value_Presentation.pptx")
print("Saved with",len(prs.slides._sldIdLst),"slides")
