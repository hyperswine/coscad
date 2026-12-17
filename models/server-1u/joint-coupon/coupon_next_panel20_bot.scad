include <BOSL2/std.scad>

difference() {
  difference() {
    cube([35, 35, 12]);
    translate([17.5, 17.5, 6]) {
      cuboid([15.4, 12.4, 20]);
    }
  }
  translate([4, -1, -1]) {
    cube([1.5, 3, 14]);
  }
}
$fn = 50;