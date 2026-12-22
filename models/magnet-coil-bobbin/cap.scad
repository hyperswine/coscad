include <BOSL2/std.scad>

difference() {
  difference() {
    difference() {
      cylinder(h = 4, r = 13);
      translate([0, 0, 2]) {
        cylinder(h = 3, r = 6.3);
      }
    }
    translate([0, 0, -1]) {
      cylinder(h = 6, r = 5.15);
    }
  }
  translate([10.3, 0, 2]) {
    cuboid([8, 1.4, 6]);
  }
}
$fn = 50;