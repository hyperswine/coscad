include <BOSL2/std.scad>

union() {
  union() {
    translate([0, 0, 2]) {
      cuboid([24, 24, 4]);
    }
    translate([0, 0, 4]) {
      cylinder(h = 9, r = 4);
    }
  }
  translate([0, 0, 13]) {
    cylinder(h = 0.6, r1 = 4, r2 = 3.4);
  }
}
$fn = 50;