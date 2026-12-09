import math, os
os.chdir('/Users/jasonqin/Documents/GitHub/coscad/models/turbofan-pip')
def zc(r,z0,z1): return f"(zcyl {r:.3f} {z1-z0:.3f} |> move 0 0 {(z0+z1)/2:.3f})"
def fr(r0,z0,r1,z1): return f"({zc(r0,z0-0.01,z0+0.01)} ⇓ {zc(r1,z1-0.01,z1+0.01)})"
def U(xs): return " ⊕ ".join(xs)
def ring(name,item,n,off=0.0): return f"{name} = "+U(f"(ω {off+k*360/n:.3f} {item})" for k in range(n))
def plate(pts,t,tilt):
    zm=sum(z for r,z in pts)/len(pts)
    h=" ⇓ ".join(f"(χ {r:.3f} (ζ {z-zm:.3f} (box 0.05 {t} 0.05)))" for r,z in pts)
    return f"(ζ {zm:.3f} (θ {tilt} ({h})))"
# ---------------- key numbers ----------------
RD=10.0          # rotor drum radius
RS=4.5           # shaft radius in the bearing
GR=0.35          # radial bearing gap (print-in-place)
GC=0.7           # vertical gap between the 45-degree cones (0.5 normal)
A=57.0           # stator underside line: z = A - r (45 degrees from the nacelle wall to the bore)
RN,RC=37.0,19.0  # nacelle and core inner radii; walls 2 mm
ZRT=66.0         # bearing ring top
# ---------------- rotor ----------------
def s_box(x,pitch,a,b,c):
    z=(b*abs(math.sin(math.radians(pitch)))+c*abs(math.cos(math.radians(pitch))))/2
    return f"(χ {x:.3f} (ζ {z:.3f} (θ {pitch:.2f} (box {a:.2f} {b:.2f} {c:.2f}))))"
n=7; r0,r1=9.5,35.6
st=[(r0+(r1-r0)*i/(n-1), 68+(50-68)*i/(n-1), 20+(15-20)*i/(n-1), 3.0+(1.6-3.0)*i/(n-1)) for i in range(n)]
f=lambda x:s_box(x[0],x[1],0.05,x[2],x[3])
fan_blade=U(f"({f(st[i])} ⇓ {f(st[i+1])})" for i in range(n-1))
# Flat foot (2026-12-09): the wedge between each blade's lower end face (22 to 40 degrees from the bed) and the bed is
# filled, so a blade stands on a strip c*sin(pitch) wide (2.8 mm at the hub, 1.2 mm at the tip) instead of on one corner.
def s_foot(x,pitch,b,c):
    sp,cp=math.sin(math.radians(pitch)),math.cos(math.radians(pitch)); z=(b*sp+c*cp)/2
    face=f"(χ {x:.3f} (ζ {z:.3f} (θ {pitch:.2f} (ψ {-b/2+0.01:.3f} (box 0.05 0.02 {c:.2f})))))"
    flat=f"(χ {x:.3f} (ψ {-b/2*cp:.3f} (ζ 0.010 (box 0.05 {c*sp:.3f} 0.02))))"
    return f"({face} ⇓ {flat})"
g=lambda x:s_foot(x[0],x[1],x[2],x[3])
fan_blade=fan_blade+" ⊕ "+U(f"({g(st[i])} ⇓ {g(st[i+1])})" for i in range(n-1))
zl1=A-GC-RD; zl2=A-GC-RS            # lower cone: z = (A-GC) - r
comp=plate([(9.5,23.3),(18.4,36.1),(12.5,42.0),(9.5,42.0)],1.6,30)
def trow(z0): return plate([(9.5,z0),(17.0,z0+10.7),(17.0,z0+13.0),(9.5,z0+13.0)],1.6,-30)
rot=["// Rotor (one piece): fan on the bed, drum, compressor row, shaft through the bearing, two turbine rows, tail cone.",
     "// All mid-air blades have a swept lower edge (about 45 degrees after the 30 degree twist), so they need no support.",
     f"fan_blade = {fan_blade}", ring("fan","fan_blade",9),
     f"comp_blade = {comp}", ring("comp","comp_blade",9,20),
     f"t1_blade = {trow(73.0)}", ring("turb1","t1_blade",11),
     f"t2_blade = {trow(88.0)}", ring("turb2","t2_blade",11,16.36),
     f"body = {zc(RD,0,zl1+0.01)} ⊕ {fr(RD,zl1,RS,zl2)} ⊕ {zc(RS,zl2-0.01,66.51)} ⊕ {fr(RS,66.5,RD,72.0)} ⊕ {zc(RD,71.99,102.01)} ⊕ {fr(RD,102,1.5,128)}",
     "main = body ⊕ fan ⊕ comp ⊕ turb1 ⊕ turb2"]
open("rotor.coscad","w").write("\n".join(rot)+"\n")
# ---------------- stator ----------------
W=2.83  # vertical thickness of the 45-degree cone wall (2 mm normal)
outer=U([zc(RN+2,0,A-RN+W+0.01), fr(RN+2,A-RN+W,RC+2,A-RC+W), zc(RC+2,A-RC+W-0.01,101.01), fr(RC+2,101,18,108)])
inner=U([zc(RN,-1,A-RN+0.01), fr(RN,A-RN,RC,A-RC), zc(RC,A-RC-0.01,101.01), fr(RC,101,16,108.02)])
strut=plate([(13.0,A-13.0),(RC+0.8,A-RC-0.8),(RC+0.8,52.0),(13.0,52.0)],2.4,0)
tent=f"(χ 9 (({'(box 10 12 0.02)'} |> move 0 0 {A-13-0.1:.2f}) ⇓ ((box 10 0.02 0.02) |> move 0 0 {A-13+6:.2f})))"
win="(ζ 87 (χ 20 (θ 45 (box 8 11 11))))"
sta=["// Stator (one piece): fan nacelle on the bed, 45-degree converging cone, core tube, nozzle, six struts and the bearing ring.",
     f"// Every underside follows z = {A} - r (45 degrees) from the nacelle wall to the bore; the ring bottom between struts is arched.",
     f"shell = ({outer}) ⊖ ({inner})",
     f"strut = {strut}", ring("struts","strut",6),
     f"tent = {tent}", ring("tents","tent",6,30),
     f"window = {win}", ring("windows","window",6,30),
     f"ring_blank = {zc(13,A-13,ZRT)} ⊖ {fr(13.01,A-13.01,RS+GR,A-RS-GR)} ⊖ {zc(RS+GR,30,80)}",
     "main = ((shell ⊖ windows) ⊕ struts ⊕ (ring_blank ⊖ tents))"]
open("stator.coscad","w").write("\n".join(sta)+"\n")
# ---------------- combined print + probes ----------------
def pref(fn,p):
    import re
    t="\n".join(l for l in open(fn).read().splitlines() if not l.startswith("//"))
    names=re.findall(r"^(\w+) =",t,flags=re.M)
    for nm in names: t=re.sub(rf"\b{nm}\b",f"{p}_{nm}",t)
    return t
R=pref("rotor.coscad","r"); S=pref("stator.coscad","s")
open("turbofan.coscad","w").write("// Print-in-place turbofan: rotor and stator in print position (fan on the bed). Two separate bodies, 0.35 mm bearing gap.\n"+R+"\n"+S+"\nmain = r_main ⊕ s_main\n")
open("probe.txt","w").write(R+"\n"+S+"\n")
