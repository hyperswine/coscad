include <BOSL2/std.scad>

union() {
  translate([0, -6.4, -8.1]) {
    cube([103, 12.8, 16.2]);
  }
  translate([129, 0, 0]) {
    xcyl(r = 2.75, l = 52);
  }
}
$fn = 50;