include <BOSL2/std.scad>

difference() {
  difference() {
    cuboid([30, 30, 4]);
    zcyl(r = 3.2, l = 10);
  }
  translate([0, 0, 1.5]) {
    cylinder(h = 0.5, r1 = 3.2, r2 = 3.7);
  }
}
$fn = 50;