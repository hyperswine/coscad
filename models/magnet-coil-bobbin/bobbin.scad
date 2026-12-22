include <BOSL2/std.scad>

difference() {
  difference() {
    union() {
      cylinder(h = 2, r = 13);
      cylinder(h = 34, r = 6.2);
    }
    translate([0, 0, -1]) {
      cylinder(h = 36, r = 5.15);
    }
  }
  translate([10.2, 0, 1]) {
    cuboid([8, 1.4, 4]);
  }
}
$fn = 50;