include <BOSL2/std.scad>

difference() {
  difference() {
    union() {
      cube([211, 15, 10]);
      translate([211, 0, 0]) {
        cube([20, 15, 5]);
      }
    }
    translate([0, 7.5, 5]) {
      xcyl(r = 1.25, l = 24);
    }
  }
  union() {
    translate([216, 7.5, 5]) {
      zcyl(r = 1.7, l = 12);
    }
    translate([226, 7.5, 5]) {
      zcyl(r = 1.7, l = 12);
    }
  }
}
$fn = 50;