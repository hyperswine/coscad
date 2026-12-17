include <BOSL2/std.scad>

difference() {
  difference() {
    difference() {
      difference() {
        cube([35, 35, 12]);
        translate([17.5, 17.5, 6]) {
          cuboid([15.8, 12.8, 20]);
        }
      }
      translate([4, -1, -1]) {
        cube([1.5, 3, 14]);
      }
    }
    translate([8, -1, -1]) {
      cube([1.5, 3, 14]);
    }
  }
  translate([12, -1, -1]) {
    cube([1.5, 3, 14]);
  }
}
$fn = 50;