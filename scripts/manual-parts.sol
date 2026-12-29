# The manual's builds whose parts are not separate files in the repository.
#
# A model is often one file of named solids with a single print plate as its `main`. For a build
# plan each physical part needs its own file, drawn where it belongs in the finished thing. Each
# row of `builds` says how to write them: the model's definitions with another `main`.
# A build's .assemble file lives beside its model and says what is a stand-in and how parts join.

# A named point with a direction, for mates and screw frames: a speck cut where the part is already
# hollow, so the solid does not change. x, y and z are CoScad expressions.
mark name normal up x y z = " |> cut (box 0.1 0.1 0.1 |> frame {name} ctr {normal} {up} |> move ({x}) ({y}) ({z}))".
# The same, then carried along by the rest of a part's placement.
markOn name normal up x y z pose = " |> cut (box 0.1 0.1 0.1 |> frame {name} ctr {normal} {up} |> move ({x}) ({y}) ({z}){pose})".

# Lists of (part, source file, main). `main` becomes `part` in the source, so a one-part file can be placed too.
from source parts = List.map (fn pm -> (part, main) = pm; (part, source, main)) parts.

# The tall lift's planned parts, each in its assembled place (see lift-tall-crank.assemble for
# the two stand-ins: the tensioner in the base, plain bores in the platform).
liftParts = [
  ("base","base |> add (carriage |> rotz 180 |> move ix i_y 0) |> add (nut |> roty 90 |> move (nut_x + 0.25 + nut_t) 0 ax |> rotz 180 |> move ix i_y 0) |> add (tscrew |> roty -90 |> move (x_end + knob_h) 0 ax |> rotz 180 |> move i_x i_y 0)"),
  ("rod_a","rod |> move (s / 2) rod_in 0"),
  ("rod_b","rod |> move (s - rod_in) (s / 2) 0"),
  ("pivot","pivot |> move d_x d_y 0"),
  ("pulley","drive |> move d_x d_y z_dp"),
  ("screw_a","screw_on"),
  ("screw_b","screw_on |> x s"),
  ("screw_c","screw_on |> move s s 0"),
  ("idler","idler |> move ix i_y seat"),
  ("belt","belt_on"),
  ("platform","(platform |> cut plan_bore |> cut (plan_bore |> x s) |> cut (plan_bore |> move s s 0)) |> z (seat + hub)"),
  ("crank","crank |> move d_x d_y stub_top"),
  ("handle","handle |> rotz 180 |> rotx 180 |> move ck_len 0 (1 + ck_t + handle_h + 0.6) |> move d_x d_y stub_top")].

# The right-angle crank build: the same lift with the bevel drive in place of the pivot, crank and
# handle. The hub and pulley are turned with the gear, which is posed for its teeth to mesh, so the
# hexagons line up. The arm's nut has a plain bore (see lift-tall-bevel.assemble).
bevelParts = List.filter (fn pm -> (part, _) = pm; not (List.has part ["pivot","crank","handle","pulley"])) liftParts + [
  ("bracket","bracket_open |> move d_x d_y 0"),
  ("pinion_shaft","pinion_on"),
  ("bearing_cap","cap |> move d_x d_y 0"),
  ("bevel_gear","gear_on"),
  ("hub","bhub |> rotz bv_ph |> move d_x d_y z_dp"),
  ("pulley","drive |> rotz bv_ph |> move d_x d_y z_dp"),
  ("key","key |> move d_x d_y 21.8"),
  ("arm","arm |> rotz (0 - 30 - bv_ang) |> rotx -90 |> move d_x (d_y + bv_j1) z_bv"),
  ("arm_nut","armnut |> cut (zcyl 4.4 30) |> rotz 75 |> z (ck_t + 6) |> rotz (0 - 30 - bv_ang) |> rotx -90 |> move d_x (d_y + bv_j1) z_bv")].

# The linear slide's planned parts, each in its assembled place (see linear-slide.assemble for the
# stand-in: the tensioner in the base). The frames are the axes of the three screw
# joints, measured from the base's corner at (x_start, -64, 0).
slideParts = [
  ("base","base |> add carriage_on |> add nut_on |> add screw_on |> frame stop_hole bot+lft+fwd top bak (stop_x - x_start) (ry + 64) (z_rail + 6.05) |> frame drive_post bot+lft+fwd top bak (0 - x_start) 64 (seat + hd + play + 0.42) |> frame idler_post bot+lft+fwd top bak (at_x - x_start) 64 (seat + hp + play + 0.42)"),
  ("table","table_on"),
  ("stop","stop_on |> frame seat top bot bak"),
  ("pulley","drive_on"),
  ("idler","idler_on"),
  ("belt","belt_on"),
  ("cap_drive","cap_d |> frame seat bot bot bak"),
  ("cap_idler","cap_i |> frame seat bot bot bak"),
  ("knob","knob_on")].

# ---- one-cylinder engine, stood upright: the model lies on its back, so every part is turned about x
upright = " |> rotx 90".
engineParts = List.map (fn pm -> (part, main) = pm; (part, main + upright)) [
  ("base","base_in" + mark "left_hole" "bak" "top" "-foot_x" "foot_y - foot_t" "foot_z" + mark "right_hole" "bak" "top" "foot_x" "foot_y - foot_t" "foot_z"),
  ("frame","frame"),
  ("piston","(piston |> move 0 top z_disc)" + mark "pin" "top" "bak" "0" "top" "z_rod"),
  ("crank","crank_up" + mark "pin" "top" "bak" "0" "throw" "z_rod"),
  ("clip","clip |> cut (block 13.4 20 10 |> move -6.7 -20 -1) |> z (disc_t + jl + 0.2) |> rotx 180 |> z z_rod"),
  ("rod","rod |> move 0 throw (z_rod + 0.2)"),
  ("bolt","bolt |> frame shoulder bot top bak 0 0 (head_h + bolt_sh)"),
  ("handle","handle_in")].

# Pump. Use compressed ring and keeper envelopes in the plan.
pumpParts = List.map (fn pm -> (part, main) = pm; (part, main + upright)) [
  ("base","base_in" + mark "left_hole" "bak" "top" "-foot_x" "foot_y - foot_t" "foot_z" + mark "right_hole" "bak" "top" "foot_x" "foot_y - foot_t" "foot_z"),
  ("frame","frame" + mark "wing_left" "top" "bak" "-wing_x" "cy_hi - wing_z" "boss_z" + mark "wing_right" "top" "bak" "wing_x" "cy_hi - wing_z" "boss_z"),
  ("crank","crank_up" + mark "pin" "top" "bak" "0" "throw" "z_rod"),
  ("clip","clip |> cut (block 13.4 20 10 |> move -6.7 -20 -1) |> z (disc_t + jl + 0.2) |> rotx 180 |> z z_rod"),
  ("rod","rod_in"),
  ("piston","piston_in |> add seal_plan_in"),
  ("wrist_pin","pin_in"),
  ("barrel","cyl_in" + mark "head_left" "bak" "top" "-20.5" "cy_hi" "z_c" + mark "head_right" "bak" "top" "20.5" "cy_hi" "z_c"),
  ("gasket","sheet_in"),
  ("head","head_in"),
  ("bolt","bolt |> frame shoulder bot top bak 0 0 (head_h + bolt_sh)"),
  ("handle","handle_in"),
  ("lock_pin","lock_in"),
  ("keeper","keeper_in")].

# ---- belt crank
beltCrankParts = [
  ("base","base" + mark "post" "top" "bak" "0" "0" "seat + hd + play + 0.4"),
  ("carriage","(carriage |> x at_x)" + mark "post" "top" "bak" "at_x" "0" "seat + hp + play + 0.4"),
  ("nut","nut_on" + mark "hole" "rt" "bak" "at_x + nut_x + 0.25 + nut_t" "0" "ax"),
  ("tension_screw","screw |> rotz 195 |> frame neck bot top bak 0 0 (x_end + knob_h - at_x - nut_x - 0.25 - nut_t) |> roty -90 |> move (x_end + knob_h) 0 ax"),
  ("drive","drive |> z seat"),
  ("idler","idler |> move at_x 0 seat"),
  ("belt","belt"),
  ("cap_drive","(cap_on |> z (seat + hd + play))" + mark "mouth" "bot" "bak" "0" "0" "seat + hd + play + 0.4"),
  ("cap_idler","(cap_on |> move at_x 0 (seat + hp + play))" + mark "mouth" "bot" "bak" "at_x" "0" "seat + hp + play + 0.4"),
  ("crank","crank |> rotz 240 |> z (seat + hp)")].

# ---- the first screw lift (the servo one): the same stand-ins as the tall lift
shortLiftParts = [
  ("base","base |> add (carriage |> rotz 180 |> move ix i_y 0) |> add (nut |> roty 90 |> move (nut_x + 0.25 + nut_t) 0 ax |> rotz 180 |> move ix i_y 0) |> add (tscrew |> roty -90 |> move (x_end + knob_h) 0 ax |> rotz 180 |> move i_x i_y 0)"),
  ("servo","servo |> move d_x d_y 0"),
  ("pulley","drive |> move d_x d_y z_dp"),
  ("screw_a","screw_on"),
  ("screw_b","screw_on |> x s"),
  ("screw_c","screw_on |> move s s 0"),
  ("idler","idler |> move ix i_y seat"),
  ("belt","belt"),
  ("platform","(platform |> cut plan_bore |> cut (plan_bore |> x s) |> cut (plan_bore |> move s s 0)) |> z (seat + hub)")].

# ---- SG90 lead-screw lifts. The servo is the rack's stand-in; its turret ends at z 36.5.
sg90Servo = "(box 11.8 22.5 28.7 |> move 0 -5.05 18.15) |> add (box 11.8 32.3 2.5 |> move 0 -5.05 20.95) |> add (zcyl 5.9 4 |> move 0 0 34.5) |> add (zcyl 2.4 4 |> move 0 0 38.5)".
sg90LiftParts = [
  ("base","base"),
  ("servo",sg90Servo),
  ("screw","screw |> z 36.7"),
  ("platform","(platform |> cut (zcyl 5.9 30)) |> z 48"),
  ("cap","cap |> z 64.1")].
sg90TwinParts = [
  ("base","base"),
  ("servo_left",sg90Servo + " |> x -20"),
  ("servo_right",sg90Servo + " |> x 20"),
  ("screw_left","screw |> move -20 0 36.7"),
  ("screw_right","screw |> move 20 0 36.7"),
  ("platform","(platform |> cut (zcyl 5.9 40 |> x -20) |> cut (zcyl 5.9 40 |> x 20)) |> z 70"),
  ("cap","cap |> z 132.2")].

# ---- thumbwheel carriage: the retainers print closed face down and are turned over to fit
thumbwheelParts = from "controls-parts.coscad" [
  ("wheel","wheel |> z 3"),
  ("keeper","keeper |> rotx 180 |> move 0 24 12.4"),
  ("cap","cap |> rotx 180 |> z 17.3")] + [("base","base.coscad","part"),("rack","rack.coscad","part |> z 3")].

# ---- DC hobby motor rack: the revision 2 holder and pinion with the first print's rack and keeper
dcRackParts = from "revision-2/plate.coscad" [
  ("holder","holder"),
  ("motor","(box 19.7 14.8 29.4 |> z (seat - 14.7)) |> add (zcyl 4 1.1 |> z (seat + 0.55)) |> add (zcyl 1 7 |> z (seat + 3.5))"),
  ("pinion","pinion |> z (seat + 1.6)")] + from "plate.coscad" [
  ("rack","rack |> move 0 15.275 rackFloor"),
  ("keeper","keeper |> move 0 24.7 (rackFloor + 4.35)")].

# ---- turbine core v3: the pads under the shaft and wheels are broken off before assembly
turbineParts = [
  ("shaft","s_core_front ⊕ s_step_front ⊕ s_mid ⊕ s_core_rear ⊕ s_collar ⊕ s_th_front ⊕ s_th_rear"),
  ("compressor","(⇋ 0 0 1 comp_wheel) |> z 40"),
  ("nose_nut","nose_nut |> z 5.8"),
  ("turbine_1","turb_wheel |> z 46"),
  ("spacer_1","spacer_part |> z 53"),
  ("turbine_2","turb_wheel |> z 62"),
  ("spacer_2","spacer_part |> z 69"),
  ("turbine_3","turb_wheel |> z 78"),
  ("coupler_nut","coupler_nut |> z 85")].

# ---- rail clamp, its screw wound part way in
clampParts = [
  ("body","railBody" + mark "hole" "fwd" "bot" "14" "-8" "10"),
  ("thumbscrew","screw |> frame axis bot top bak 0 0 22 |> rotx -90 |> move 14 -30 10")].

# ---- captive spring, the larger print (the base's floor is 2 thick)
springParts = [("base","base.coscad","part"),("rotor","rotor.coscad","part |> z 2"),("pinion","pinion.coscad","part |> z 4"),
  ("carriage","carriage.coscad","part |> z 4"),("keeper","keeper.coscad","part |> z 6.35")].

# ---- two-hand top: the stem's peg goes down into the body
topParts = [("body","body.coscad","part"),("stem","stem.coscad","part |> z 29.5")].

# ---- one-wheel suspension: every part is drawn in its place in suspension.coscad (the *On names)
oneWheelParts = [("fork","fork"),("rim","rimOn"),("tyre","tyreOn"),("washer","washerOn"),("axle","axle"),
  ("seat","seatOn"),("spring","springOn"),("body","bodyOn"),("pin","pinOn")].

# ---- bolted gliders, posed as assembly.sol poses them. Wing screws stand square to each saddle flange,
# tail screws to the platform, which the balanced glider tilts about (y 184, z 19). Its stab and fin are written level and
# tilted by their `fixed` lines, so that the planner sees them as the thin flat parts they are.
flange side = " |> roty {if side == "r" then "-6" else "6"} |> rotx -2.5 |> z 44".
flangeX side = if side == "r" then "15" else "-15".
wingMarks name normal up height side =
  markOn "{name}_{side}1" normal up (flangeX side) "26.4" height (flange side) + markOn "{name}_{side}2" normal up (flangeX side) "74.4" height (flange side).
gliderParts tilt screws platTop finAt headAt nutAt =
  tail = if tilt == "0" then "" else " |> move 0 -184 -19 |> rotx {tilt} |> move 0 184 19";
  tailMarks = fn name normal up height -> String.join "" (List.map (fn s -> (n, x, y) = s; markOn "{name}_t{n}" normal up x y height tail) screws);
  wing = fn side -> "(part{if side == "r" then "" else " |> mirror 0 1 0"} |> rotz 90 |> x 2 |> roty -6 |> rotx -2.5 |> z 44{if side == "r" then "" else " |> mirror 1 0 0"})" + wingMarks "seat" "top" "bak" "4.1" side;
  [("fuselage","fuselage.coscad","part" + wingMarks "hole" "top" "bak" "0" "r" + wingMarks "hole" "top" "bak" "0" "l" + wingMarks "nut" "bot" "bak" "-3.1" "r" + wingMarks "nut" "bot" "bak" "-3.1" "l" + tailMarks "hole" "top" "bak" platTop + tailMarks "nut" "bot" "bak" nutAt),
   ("wing_right","wing-right.coscad",wing "r"),
   ("wing_left","wing-left.coscad",wing "l"),
   ("stab","stab.coscad","part |> rotz 90 |> move 0 161 19"),
   ("fin","fin.coscad","(part |> move 0 164 {finAt})" + String.join "" (List.map (fn s -> (n, x, y) = s; mark "seat_t{n}" "top" "bak" x y headAt) screws))].
boltedGliderParts = gliderParts "0" [("1","6.5","197"),("2","-6.5","171")] "19" "22.2" "26.2" "17.1".
balancedGliderParts = gliderParts "5.5" [("1","4.5","194"),("2","-4.5","174")] "19" "21.4" "23.4" "17.3".

# ---- bow launcher, the carriage near the bumper end, where it goes on. Its six screws have head and nut on the riser.
launcherScrews = [("ra","13.5","12"),("rb","13.5","-12"),("la","-13.5","12"),("lb","-13.5","-12")].
limbHoles side = String.join "" (List.map (fn s -> (n, y, z) = s; if String.startsWith side n then mark "hole_{n}" "rt" "top" "1.4" y z else "") launcherScrews).
launcherParts = [
  ("rail","rail.coscad","part" + mark "hole_1" "top" "bak" "6" "0" "-6.1" + mark "hole_2" "top" "bak" "14" "0" "-6.1"),
  ("carriage","carriage.coscad","part |> x -60"),
  ("riser","riser.coscad","part" + String.join "" (List.map (fn s -> (n, x) = s; mark "seat_{n}" "top" "bak" x "0" "25.9" + mark "nut_{n}" "bot" "bak" x "0" "-27.9") [("1","6"),("2","14")])
     + String.join "" (List.map (fn s -> (n, y, z) = s; mark "seat_{n}" "rt" "top" "21.9" y z + mark "nut_{n}" "lft" "top" "-7.9" y z) launcherScrews)),
  ("limb_right","limb.coscad","part" + limbHoles "r"),
  ("limb_left","limb.coscad","(part |> rotx 180)" + limbHoles "l"),
  ("bumper","bumper.coscad","part")].

# ---- two-cylinder engine (V-twin), stood upright like the one-cylinder one. Three stand-ins, said in
# its .assemble and on its page: the pistons have no side ridges (the real ones slide up the cylinder's
# grooves at 45 degrees, a motion the planner cannot make), the base has plain bores for the foot bolts
# (a cylinder overhangs each, so a screw cannot arrive along its own axis), and the clip's mouth is widened.
twinPiston boss tapAt turn = "((block (2 * ph) p_len disc_t |> move (0 - ph) p_lo 0 |> cut (score |> y 12) |> cut (score |> y 9.5){boss} |> cut (tap |> z {tapAt})) |> move 0 reach z_disc |> rotz {turn})".
twinEngineParts = List.map (fn pm -> (part, main) = pm; (part, main + upright)) [
  ("base","(base |> cut (plan_bore |> move foot_x foot_z 0) |> cut (plan_bore |> move (0 - foot_x) foot_z 0) |> rotz 180 |> rotx -90 |> y (foot_y - foot_t - base_t))"
     + mark "left_hole" "bak" "top" "-foot_x" "foot_y - foot_t" "foot_z" + mark "right_hole" "bak" "top" "foot_x" "foot_y - foot_t" "foot_z"),
  ("frame","frame"),
  ("piston_right",twinPiston "" "disc_t" "(0 - lean)" + markOn "pin" "top" "bak" "0" "reach" "z_rod" " |> rotz (0 - lean)"),
  ("piston_left",twinPiston " |> add (pillar 8 lift |> z disc_t)" "(disc_t + lift)" "lean" + markOn "pin" "top" "bak" "0" "reach" "z_rod + lift" " |> rotz lean"),
  ("crank","crank_up" + mark "pin" "top" "bak" "0" "throw" "z_rod"),
  ("clip","clip |> cut (block 13.4 20 10 |> move -6.7 -20 -1) |> z (disc_t + jl + 0.2) |> rotx 180 |> z z_rod"),
  ("rod_right","rod |> rotz (0 - swing) |> move 0 throw (z_rod + 0.2)"),
  ("rod_left","rod |> rotz swing |> move 0 throw (z_rod + rod_t + 0.4)"),
  ("handle","handle_in")] + [
  ("bolt","bolt |> frame shoulder bot top bak 0 0 (head_h + bolt_sh)"),
  ("pin_bolt","pin_bolt |> frame shoulder bot top bak 0 0 (head_h + pin_sh)")].

# The tap test rig: body, cap and tap washer from rig.coscad, the gasket from seals.coscad, each in
# its place with the body's neck up (see tap-test-rig.assemble). The cap is turned over, flat face to
# the gasket. No hardware: the yoke and its thumb screw are drawn where they clamp the cap.
tapRigParts = [
  ("body","rig.coscad","body"),
  ("cap","rig.coscad","cap |> rotx 180 |> z -2"),
  ("yoke","rig.coscad","yokeOn"),
  ("screw","rig.coscad","screwOn"),
  ("washer","rig.coscad","washer |> z 9"),
  ("gasket","seals.coscad","gasket |> z -2")].

# The TPU bumper on its PLA test cylinder. The bumper is a stand-in with a plain loose bore: the real
# sleeve is 0.4 mm under the cylinder with a bead inside, and the planner cannot stretch it.
bumperParts = [
  ("cylinder","bumper.coscad","cylinder"),
  ("bumper","bumper.coscad","(bumper |> cut (pillar 15.05 8.1 |> z 6)) |> rotx 180 |> z 46")].

# The vacuum test chamber: every part from chamber.coscad in its place, valve open. The hose stands
# straight up from the barb with its end bored out past the barb's ridges (the real end stretches on).
# The marks put a frame on each screw's own axis: a screw joint turns about its mate's frame.
chamberParts = [
  ("body","body" + mark "valve" "top" "bak" "vx" "0" "top"),
  ("diaphragm","diaphragmOn"),
  ("bonnet","bonnetOn" + mark "seat" "bot" "bak" "vx" "0" "top" + mark "roof" "top" "bak" "vx" "0" "top + dia_t + 9"),
  ("thumb","thumbOpen" + mark "under" "bot" "bak" "vx" "0" "top + dia_t + 9"),
  ("washer","washer |> move (0 - cx) 0 top"),
  ("hose","(hose |> cut (xcyl 4.1 15 |> move -68 0 5)) |> roty -90 |> move (bx + 5) 0 (48 + 75)")].

# The two cam mechanisms of cams.coscad, each part in its place (the *On names). The timing shaft's
# spacers are placed one by one, as spOn places them together.
onShaft = " |> rotx 90 |> rotz 90 |> move ".
camTimingParts = [
  ("stand","standUp"),
  ("spacer_a","spacerEnd" + onShaft + "0.4 0 ax_h"),
  ("cam_1","camOn1"),
  ("spacer_b","spacerMid" + onShaft + "(c1x + cam_w) 0 ax_h"),
  ("cam_2","camOn2"),
  ("spacer_c","spacerMid" + onShaft + "(c2x + cam_w) 0 ax_h"),
  ("cam_3","camOn3"),
  ("spacer_d","spacerEnd" + onShaft + "(c3x + cam_w) 0 ax_h"),
  ("shaft","shaftOn" + mark "end" "rt" "top" "win + j2_len" "0" "ax_h"),
  ("nut","nutOn" + mark "seat" "lft" "top" "win + j2_len" "0" "ax_h"),
  ("follower_1","follOn1"),
  ("follower_2","follOn2"),
  ("follower_3","follOn3")].
camLeverParts = [
  ("plate_part","plate" + mark "post" "top" "bak" "0" "0" "cam_z + cam_t + 0.3"),
  ("follower","followerB |> move 0 (r0 + 0.2) pl_t"),
  ("cam","camTurn0"),
  ("nut","nutOnB" + mark "seat" "bot" "bak" "0" "0" "cam_z + cam_t + 0.3")].

# The Pascal press: body, both plungers down on their ledges with their rings drawn squeezed in the
# grooves, and the bleed plug with a plain stem (see pascal-press.assemble).
pressParts = [
  ("body","body"),
  ("plunger_large","(plunger_l |> add rings_l) |> move x_l 0 ledge"),
  ("plunger_small","(plunger_s |> add rings_s) |> move x_s 0 ledge"),
  ("plug","plug_plan |> move x_s 0 ledge")].

# The compound microscope's tube: the rack on the body tube, each silicone washer with its cap, and
# the sleeve with its spring bump as loaded (see compound-microscope.assemble).
microscopeParts = [
  ("sleeve","sleeve_fit"),
  ("bodytube","bodytube_in |> add rack_in"),
  ("objective","objective_in"),
  ("nose","nose_in |> add front_in"),
  ("eyepiece","eyepiece_in"),
  ("eyecap","eyecap_in |> add eye_in"),
  ("shaft","shaft_in"),
  ("pin","pin_in")].

# (folder in the manual's workspace, the model's folder, its assembly, its parts)
builds =
  [("lift","models/gt2-screw-lift","lift-tall-crank",from "lift-tall.coscad" liftParts),
   ("liftbevel","models/gt2-screw-lift","lift-tall-bevel",from "lift-tall.coscad" bevelParts),
   ("slide","models/gt2-linear-slide","linear-slide",from "linear-slide.coscad" slideParts),
   ("engine","models/one-cylinder-engine","one-cylinder-engine",from "engine.coscad" engineParts),
   ("beltcrank","models/gt2-belt-crank","belt-crank-build",from "belt-crank.coscad" beltCrankParts),
   ("shortlift","models/gt2-screw-lift","screw-lift",from "lift.coscad" shortLiftParts),
   ("sg90lift","models/sg90-lift","sg90-lift",from "plate.coscad" sg90LiftParts),
   ("sg90twin","models/sg90-lift/twin","sg90-lift-twin",from "plate.coscad" sg90TwinParts),
   ("thumbwheel","models/thumbwheel-200","thumbwheel-carriage",thumbwheelParts),
   ("dcrack","models/dc-hobby-rack","dc-motor-rack",dcRackParts),
   ("turbine","models/turbine-core/v3","turbine-core",from "turbine-core-v3.coscad" turbineParts),
   ("clamp","models/general-purpose-clamp","rail-clamp",from "rail-clamp-plate.coscad" clampParts),
   ("spring","models/captive-spring-demo/larger","captive-spring",springParts),
   ("top","models/two-hand-top","two-hand-top",topParts),
   ("glider","models/bolted-glider","bolted-glider",boltedGliderParts),
   ("glider2","models/bolted-glider-balanced","bolted-glider-balanced",balancedGliderParts),
   ("launcher","models/pla-bow-launcher","bow-launcher",launcherParts),
   ("onewheel","models/one-wheel-suspension","one-wheel-suspension",from "suspension.coscad" oneWheelParts),
   ("engine2","models/two-cylinder-engine","two-cylinder-engine",from "engine.coscad" twinEngineParts),
   ("pump","models/piston-vacuum-pump","piston-vacuum-pump",from "pump.coscad" pumpParts),
   ("taprig","models/tpu-seals-and-bumper","tap-test-rig",tapRigParts),
   ("bumper","models/tpu-seals-and-bumper","bumper-on-cylinder",bumperParts),
   ("chamber","models/vacuum-test-chamber","vacuum-test-chamber",from "chamber.coscad" chamberParts),
   ("camtiming","models/cam-demos","cam-timing",from "cams.coscad" camTimingParts),
   ("camlever","models/cam-demos","cam-leverage",from "cams.coscad" camLeverParts),
   ("press","models/pascal-press","pascal-press",from "press.coscad" pressParts),
   ("microscope","models/compound-microscope","compound-microscope",from "microscope.coscad" microscopeParts)].

# What each build's pictures cannot show, put at the top of its page: (build, html).
notes = [
  ("galilean-telescope","<p>A 3x Galilean telescope under 200 mm long, printed in PETG around two bought lenses: a barrel, a drawtube focused by a rack and a thumbwheel pinion, a screw cap for the eyepiece, a threaded ring for the objective and a threaded pin that keeps the pinion shaft in. <b>Revision 3 has not been printed yet, so the fits are untried.</b></p><p>What the pictures do not show. The drawtube goes in from the objective end with its flats to the barrel's pads, and a spring finger presses on it as it passes. The objective ring is drawn smooth and dropped in; the printed one is threaded and screws down onto the lens. Screw the pin in until its head seats, about two and a half turns, not the count the step gives.</p>"),
  ("compound-microscope","<p>The tube of a compound microscope, using the telescope's focusing parts: a body tube that slides in a sleeve, moved by a rack and a thumbwheel pinion, with a nose cap over the objective and an eyecap over the eyepiece. Printed in PETG around two bought lenses; there is no stand. <b>Not printed yet, so the fits are untried.</b></p><p>What the pictures do not show. The rack is part of the body tube, and a silicone washer rides inside each cap. The order is for a bench with no stand: the body tube stands on its eyecap and everything else goes on from above. The fine carriage and the drag hardware are fitted afterwards, as the model's README describes.</p>"),
  ("vacuum-test-chamber","<p>A small closed PETG chamber (about 58 cm3 inside) for testing the piston vacuum pump: a diaphragm valve, a port for a vacuum gauge and a TPU hose to the pump's inlet. Printed: the body, the bonnet and the thumb screw (PETG), and the diaphragm, the gauge washer and the hose (TPU). The gauge is bought. <b>The parts have not been fitted together yet, and the gauge port's thread (G 1/4) was chosen without measuring a gauge.</b></p><p>What the pictures do not show. The hose is a soft tube 150 mm long: it is drawn standing straight up, and bends over to the pump's collared inlet. Its ends are 0.7 mm under the barbs and stretch on. The gauge screws into the second boss onto the washer, with thread tape if it leaks. The diaphragm is the valve's only seal: the bonnet clamps its rim, hand tight, and the thumb screw pushes its middle 1.5 mm down onto the seat to shut the chamber off. Wind the screw out to open it.</p>"),
  ("pascal-press","<p>A small water-filled press that shows Pascal's principle: a 12 mm bore and a 24 mm bore joined at the bottom, so a push on the small plunger lifts the large one with up to four times the force and a quarter of the travel (40 mm in, 10 mm up). Body and plungers in PETG, piston rings and a bleed plug in TPU. <b>It has not been printed yet, so the fits and the seals are untried.</b></p><p>What the pictures do not show. Each plunger has two TPU rings, drawn already in their grooves: stretch them over the crown first, with a little silicone grease or dish soap. The water goes in between steps 1 and 2: with the large plunger down, fill the small bore to the brim, then start the small plunger with its bleed hole open and push until water, not air, comes out of the hole. Then press the plug in (step 3). Pull the plug before taking it apart, over a sink.</p>"),
  ("cam-timing","<p>A camshaft that shows timing: turn the thumb wheel and three followers rise and fall one after another. All printed, nothing bought. <b>It has not been assembled yet, so the fits are untried.</b></p><p>What the pictures do not show. The shaft is a hexagon and each cam's bore is one too, so a cam goes on in any of six positions, 60 degrees apart: that choice is the timing. The drawing has them a third of a turn apart. Set them all alike and the followers lift together; half a turn apart and one is up while the other is down. The plan puts the spacers and cams in from the front and then pushes the shaft through them; by hand it is easier to push the shaft in a little at a time and thread each one on as it comes: long spacer, cam, short spacer, cam, short spacer, cam, long spacer. The followers come back down by their own weight.</p>"),
  ("cam-leverage","<p>A lever and cam that show leverage changing through one stroke. The cam's radius grows slowly for the first 110 degrees (the follower moves 3 mm, about 45 to 1 at the grip) and quickly for the next 60 (10 mm, about 7 to 1). All printed, nothing bought. <b>It has not been assembled yet, so the fits are untried.</b></p><p>What the pictures do not show. Turn the lever clockwise from where it is drawn; it stops on the rails just past 170 degrees. Press the follower's head toward the cam with a finger while you move the lever, with the plate flat on a table: on the first part the lever wins easily, on the second the finger can hold it. The grooves on the cam are every 10 degrees, read at the follower's nose; the scale on the rail is every 2 mm, read at the groove across the follower.</p>"),
  ("one-wheel-suspension","<p>A push toy that shows a suspension working: one wheel in a fork, the fork's stem sliding in a sleeve under a handle, and a TPU spring between them. No hardware. <b>It has not been assembled yet, so the fits are untried.</b></p><p>What the pictures do not show. The tyre is TPU and is stretched over the rim like a sock before the wheel goes into the fork; the washer sits on the rim's plain side, inside the tyre's lip, and goes in with the wheel. The axle and the pin are push fits with a flat that was the bed side. Before the pin goes through the stem, press the body down about 1 mm against the spring.</p>"),
  ("spiral-launcher-pip","<p>A spiral-spring glider launcher in three printed parts, no hardware. <b>It has not been assembled yet, so the fits and the launch are untried.</b></p><p>The two steps leave out what the planner cannot draw, so read <b>Fitting</b> under them first. The rotor goes on first but is left about 10 mm short of home, so its gear passes over the rack while the carriage slides in; it is pressed home last, with the carriage at the stop. The other way round does not work: with the carriage on, the spring cannot get past the rack. The plan draws the frame without its snap lip and latch teeth, and the rotor without gear teeth.</p><p>The glider is its own build: <a href=\"../bow-glider/index.html\">bow-glider</a>.</p>"),
  ("clutch-gearbox","<p>Three gears and a dog clutch, all printed: no screws, pins or springs. <b>It has not been assembled yet, so the fits are untried.</b></p><p>What the pictures do not show. The posts' tops are split and carry a lip: each gear and the knob is pressed down until the lip clicks out above it. The plan draws the base without the lips and the fork without its detent bump. <b>Step 4</b> is two parts: put the fork's half ring into the collar's groove first, collar teeth down, then lower both together, the fork onto the square post and the collar over the round one. Under the steps, <b>In use</b> shows the clutch going out and in.</p>"),
  ("belt-drive-crank","<p>The belt propeller drive with the hand crank. The belt has its own picture but is put on by hand: round the pulleys and idlers as drawn, teeth inwards on the pulleys. It goes on <b>before</b> the two bars, because a bar with its pillars and shaft is a closed ring the belt cannot pass. Leave the tensioner's screw finger tight at the inner end of its slot, then slide it out until the belt is taut and tighten it.</p><p>The legs are held only by their nuts' fit in the pockets, so one can drop off when the base is lifted. The propeller, its spacers and its split collar are not shown: they go on the output shaft last.</p>"),
  ("belt-drive-motor","<p>The belt propeller drive with the motor plate in place of the crank and its bar. The belt has its own picture but is put on by hand: round the pulleys and idlers as drawn, teeth inwards on the pulleys. It goes on <b>before</b> the output bar and the motor plate. Slide the tensioner out until the belt is taut, then tighten its screw.</p><p>Not shown: the TT motor lies on the plate with its shaft down in the drive pulley's socket, held by the motor bridge, and the propeller, spacers and split collar go on the output shaft. The legs are held only by their nuts' fit in the pockets.</p>"),
  ("one-cylinder-engine","<p>A hand-cranked model of a one-cylinder engine: turning the crank moves the piston. <b>It has not been assembled yet, so the fits are untried.</b></p><p>Nothing holds the piston up until its bolt is in (step 9): hold it, or lay the engine on its back for steps 4 to 9. Keep both rod bolts finger tight so the rod can turn. The clip snaps over the shaft's groove behind the frame. A motor sleeve fits the same hexagon as the hand crank.</p>"),
  ("piston-vacuum-pump","<p>Revision 2. The original pump printed and assembled. The new seals and drive parts still need physical trials. Fit two printed TPU O-rings to the piston before fitting the wrist pin. Use the rings and push washer from plate_tpu. The drawing shows their installed envelopes. Keep the crank bolt finger tight so the rod can turn.</p><p>Put the notched gasket corner nearest the collared inlet. Each tongue must cover a round port, opening into the pocket opposite. Fit the drive over the hex, line up the holes, insert the cross pin and press the TPU keeper over its end. TT and servo adapters use the same pin.</p>"),
  ("crank-slider","<p>The crank and slider of <code>examples/motion/pump</code>: an 8 mm crank and a 30 mm rod push a piston along a slide against a constant 20 N. <b>Play mechanism</b> below shows one turn in 5 degree steps, with the driving torque at each pose (0.166 N m at most). It is an example of <code>coscad motion</code>, drawn as plain blocks, not a model to print.</p>"),
  ("four-bar-linkage","<p>The parallelogram four-bar of <code>examples/motion/pump</code>: two equal cranks joined by a rod, swept from 30 to 150 degrees. <b>Play mechanism</b> below shows the sweep; the second crank follows the first turn for turn. It is an example of <code>coscad motion</code>, drawn as plain blocks, not a model to print.</p>"),
  ("belt-crank-build","<p>The first GT2 belt crank: two equal pulleys on a closed belt, with a screw tensioner. The belt has its own picture (step 5) but goes on with the pulleys: put it round both, teeth inwards, and lower the two onto their posts together. Tighten it last, with the tension screw.</p>"),
  ("screw-lift","<p>The first GT2 screw lift, driven by a servo. For the taller ones, see <a href=\"../lift-tall-crank/index.html\">lift-tall-crank</a> and <a href=\"../lift-tall-bevel/index.html\">lift-tall-bevel</a>.</p><p>What the pictures do not show. <b>Before step 1</b>, fit the tensioner: slide the carriage into its rails from inside the frame, drop the nut in, and turn the tension screw a few turns into it. <b>The drive pulley</b> has a horn screw down its tube, into the servo. <b>The belt</b> goes on with the three screws, then is pulled out past the idler post. <b>The platform</b> is stood on the three screw tips and wound down by turning the drive pulley, so all three threads pick up together; the pictures show it wound down. Then tighten the belt lightly with the knob.</p>"),
  ("sg90-lift","<p>A platform on one lead screw, turned by an SG90 servo. The picture of the platform shows it in place: the real one is threaded onto the screw, and goes over the guide rod with it.</p>"),
  ("sg90-lift-twin","<p>The two-screw SG90 lift. The picture of the platform shows it in place: the real one is stood on both screw tips and wound down by turning the two screws together, so it stays level.</p>"),
  ("bow-launcher","<p>The printed bow launcher, stood on the rail's rear end. It can also be built lying down; the order is the same. <b>The bow stores energy: keep clear of its line once the string is on.</b></p><p>Not shown: the glue under the bumper, the string, the carriage's M3 screw and the drop-in latch pin. Fit the string last, 455 mm between hole centres, through the tip holes and the carriage's slot. The glider it throws is <a href=\"../bow-glider/index.html\">bow-glider</a>.</p>"),
  ("bolted-glider","<p>The body stands on a narrow keel, so hold it while only one wing is on, or build it in a cradle. The wing nuts are pushed up into their open channels and held with a finger until the screw catches. The ballast in the nose is not shown.</p>"),
  ("bolted-glider-balanced","<p>The rebalanced version of <a href=\"../bolted-glider/index.html\">bolted-glider</a>. The body stands on a narrow keel, so hold it while only one wing is on, or build it in a cradle. The wing nuts are pushed up into their open channels and held with a finger until the screw catches.</p>"),
  ("turbine-core","<p>Break off the small pads printed under the shaft and wheels first; the pictures leave them out.</p>"),
  ("joint-bayonet","<p>A bayonet twist-lock. Part of the <a href=\"https://github.com/hyperswine/coscad/tree/main/models/joint-sampler\">joint sampler</a>: hardware-free PLA or PETG joints. <b>Not printed yet, so the fits are untried.</b></p><p>Line the collar's two slots up with the pins and push it down onto the flange, then twist it 60 degrees and let go. Pulled apart, each pin drops into a notch, so it cannot turn back until you push the halves together again.</p>"),
  ("joint-snap-pin","<p>A split snap pin through two plates. Part of the <a href=\"https://github.com/hyperswine/coscad/tree/main/models/joint-sampler\">joint sampler</a>: hardware-free PLA or PETG joints. <b>Not printed yet, so the fits are untried.</b></p><p>The picture shows the pin without its barb, because the planner cannot bend the prongs. The real pin's prongs close as it goes through and spring out under the lower plate. Push it in once: it is not meant to come out.</p>"),
  ("joint-bowtie","<p>A bowtie (butterfly) key joining two tiles edge to edge. Part of the <a href=\"https://github.com/hyperswine/coscad/tree/main/models/joint-sampler\">joint sampler</a>: hardware-free PLA or PETG joints. <b>Not printed yet, so the fits are untried.</b></p><p>The two tiles are the same part, one turned around. A tight key (0.05 mm clearance) prints beside the 0.15 one: tap it in.</p>"),
  ("joint-crush-rib","<p>A crush-rib press fit. Part of the <a href=\"https://github.com/hyperswine/coscad/tree/main/models/joint-sampler\">joint sampler</a>: hardware-free PLA or PETG joints. <b>Not printed yet, so the fits are untried.</b></p><p>The picture shows the holes without their ribs. The real holes have three thin ribs that crush as the peg goes in and then grip it. Try both holes: the left has 0.15 mm interference, the right 0.25.</p>"),
  ("joint-clip-hinge","<p>A C-clip snap hinge. Part of the <a href=\"https://github.com/hyperswine/coscad/tree/main/models/joint-sampler\">joint sampler</a>: hardware-free PLA or PETG joints. <b>Not printed yet, so the fits are untried.</b></p><p>Fold the clip leaf over so its open C faces the pin, and press it straight down until it snaps on (the picture shows the mouth wider than it is, because the planner cannot spring the lips). Then unfold it. It swings from folded flat to about 115 degrees past open.</p>"),
  ("joint-crane","<p>A working desk crane held together by eight kinds of printed joint: no screws from a shop, no glue. The only thing to add is about 1 m of thin cord. <b>Not assembled yet, so the fits here are untried</b>, though most are copied from joints that printed well.</p><ul><li><b>Bayonet:</b> the hook holder. The load pulls the pins into their notches, so it locks itself; push up and twist to change the tool.</li><li><b>Printed bolts and nuts:</b> the boom's pivot, the bolt that locks the boom at 10, 30 or 50 degrees, and the pawl.</li><li><b>Bowtie keys:</b> dock to base.</li><li><b>Wedged tenon:</b> the hook's shank in the tool plug.</li><li><b>Crush ribs:</b> the pulley's peg and the crank's knob.</li><li><b>C-clip:</b> keeps the crank in.</li><li><b>D-shaft</b> in the drum, and a plain <b>post and sleeve</b> the mast turns on.</li></ul><p>What the pictures do not show. Press the knob and the pulley's peg in while the crank and the boom are still on the table: they need a firm push, and the boom should lie flat. Leave the pawl's nut loose enough for the pawl to fall by itself. The hook, wedge, tool and holder go together in the hand; slide the holder over the pins, twist it 60 degrees and let go. <b>The cord:</b> tie one end through the small hole in the drum before the drum goes in (step 5). It leaves over the top of the drum, runs up between the mast's cheeks and over the pulley, and goes down through the top of the holder, where a knot inside keeps it. Seen from the handle, turn the crank anticlockwise to lift: the pawl clicks and holds the load. To lower, take the weight on the crank and hold the pawl's finger up.</p><p>The boom, crank and clip are drawn without their ribs or with an open mouth, because the planner cannot crush or spring a part. Print the real ones. Source and print jobs: <a href=\"https://github.com/hyperswine/coscad/tree/main/models/joint-crane\">joint-crane</a>.</p>"),
  ("magnet-coil-bobbin","<p>A winding former for the pulse magnet board's coil: a 12 mm tube with a fixed hex flange, and a hex nut that screws onto the tube's end as the second flange. Both parts are printed in PETG; there is no hardware. Printed on 2026-12-21: the nut fits and screws on well. It has not been wound yet.</p><p>What the pictures do not show. The wire starts in the slot of the fixed flange and finishes in the nut's slot. An M8 bolt or an 8 mm rod can go through the bore as a core, and the nut comes off to slide the finished coil off.</p>"),
  ("snap-pin-v2-build","<p>The second try at the <a href=\"../joint-snap-pin/index.html\">split snap pin</a>: two test stacks, each a pin pushed through two 4 mm plates, one with the barb 0.55 mm proud of the hole and one 0.70 mm. All printed, no hardware. The first pin pulled straight out of its PETG plates; <b>how these two hold is not recorded yet.</b></p><p>The pictures show the pins without their barbs, because the planner cannot bend the prongs: the real prongs close as the pin goes through and spring out under the lower plate. Hold the two plates together in your hand and push the pin through. Print <code>snap_pin_055</code> and <code>snap_pin_070</code>, not the stand-in.</p>"),
  ("pinecil-holder","<p>A folding desk stand for a Pinecil V2 soldering iron: a base frame and two hinged uprights that cradle the iron's body at 20 degrees with the tip in free air. All three parts are printed in PETG with no hardware; the iron is bought. <b>Printed once (2026-12-21): the parts fitted, but the hinges were loose and the uprights fell off. A tightened base has been drawn; how it holds is not recorded yet.</b></p><p>What the pictures do not show. Each upright's hinge pin snaps down into a C-clip ring on the base: press until it clicks, then swing it back against its stops. The base is drawn with a widened clip mouth, because the planner cannot spring the clip open. Print <code>base.coscad</code>, not the stand-in.</p>"),
  ("monitor-phone-mount","<p>A one-piece printed saddle that sits on the top edge of a monitor and holds a phone on its long edge as a webcam, rear camera toward you. Only the mount is printed (PLA, no supports); the monitor edge and the phone in the pictures are stand-ins. Nothing clips or screws: the mount drops over the edge and the phone stands in the slot. <b>Not printed yet, so both fits are untried.</b></p>"),
  ("blink-sync-holder-build","<p>A cradle that holds a small network module on a desk leg, riding on the top track of the <a href=\"../rail-clamp/index.html\">rail clamp</a>. The frame, bar, two depth screws and lock screw are printed, with no bought hardware; the clamp is an earlier print, and the leg and module are yours. <b>No print result is recorded yet, so the fits are untried.</b></p><p>What the pictures do not show. The clamp's own thumbscrew holds it on the leg before step 1. Pass the cable's plug down through the hole in the seat before standing the module on it (step 4). Hold the bar against the module until the first depth screw is through it.</p>"),
  ("server-1u-v2-box","<p>The screwless second version of the <a href=\"../server-1u-box/index.html\">1U box</a> (440 x 200 x 44 mm) for small boards: two tray halves and two lid halves in PETG. The right half slides down onto four dovetail tongues on the left half's seam wall, and each lid presses on until its four tabs click into grooves inside the walls. <b>This version has not been printed yet</b>; its dovetail and snap-tab fits were proven on a joint coupon.</p><p>What the pictures do not show. The lids are drawn without their snap ridges, because the planner cannot bend a tab. The 40 mm fan on each half's rear wall and its four screws are not drawn.</p>"),
  ("server-1u-v3-shelf","<p>A three-tier shelf for the 1U boxes, all printed in PETG with no screws: two side panels with ledges, four L-section cross ties and eight wedges. <b>Not printed yet.</b> The wedged tenon was proven on a joint coupon; the tie splice was not.</p><p>What the pictures do not show. <b>Before step 1</b>, make each tie from its two halves by sliding the dovetail splice together sideways; it cannot come apart once both ends are in the panels. Steps 1 to 5 are easier with the panels lying down than as drawn. Each tie end is a tenon pushed through a panel and locked by a wedge tapped down outside it. The four bottom wedges sit under the top ties' ends, so start each one from the side above its slot, then slide it down. The finished shelf takes three boxes, which just sit on the ledges.</p>"),
  ("tap-test-rig","<p>A PETG rig that screws onto a 3/4 inch BSP garden tap and puts mains water behind a printed TPU gasket. Everything is printed and nothing is bought: the body, cap and yoke (PETG), the thumb screw, and the gasket and tap washer (TPU). <b>The parts have not been fitted together yet, so the fits and the printed thread are untried.</b></p><p>What the pictures do not show. There are no screws through the flange: the four small holes in the pictures are in the gasket only, left from the first drawing, and nothing goes through them. The body's flange and the cap are plain. The yoke slides on from the side, its two hooks over the back of the flange and its bridge under the cap; the thumb screw in the bridge then presses the cap onto the gasket, hand tight. Nothing holds the gasket and cap until the yoke is on, so hold them. Then screw the rig onto the tap hand tight. For the O-ring test, leave the gasket out and turn the cap over, so its groove holds the O-ring against the flange. <b>With the cap on, the rig sees full mains pressure: stand to the side and do not leave it under pressure unattended.</b></p>"),
  ("bumper-on-cylinder","<p>A TPU 95A bumper cap that snaps onto the end of a 30 mm PLA test cylinder, to try how printed TPU takes knocks. Both parts are printed and there is no hardware. <b>Neither is printed yet, so the stretch and the snap are untried.</b></p><p>The picture shows the bumper with a plain loose bore, because the planner cannot stretch it. The real sleeve is 0.4 mm under the cylinder and has a bead inside: stretch it over the end and push until the bead clicks into the groove. The cylinder has a groove at each end, so it takes a second bumper.</p>"),
  ("two-cylinder-engine","<p>A hand-cranked 90 degree V-twin: turn the crank and one crank pin drives two rods and two pistons. Everything is printed, with no supports, tools or bought hardware: the engine's parts in PLA, plus four short bolts and one long one. <b>Printed and assembled on 2026-12-15; it turns well.</b></p><p>What the pictures do not show. Each piston has a ridge on both sides, so it does not go straight in from the front as drawn: hold it just under its cylinder, ring lines outward and bolt hole forward, and slide it up into the grooves. The piston with the boss goes in the left cylinder, and both go in before the crank. The two foot bolts are screwed in, not pushed. The clip snaps over the shaft's groove behind the frame. Keep the three rod bolts finger tight so the rods can turn.</p>")].
