include <BOSL2/std.scad>

union() {
  union() {
    union() {
      translate([0, 0, 2.5]) {
        xcyl(r = 2.5, l = 36.6);
      }
      translate([12.3, -2.5, 0]) {
        cube([6, 10.5, 5]);
      }
    }
    translate([-18.3, -2.5, 0]) {
      cube([6, 10.5, 5]);
    }
  }
  translate([-18.3, 6, 0]) {
    cube([36.6, 30, 3]);
  }
}
$fn = 50;