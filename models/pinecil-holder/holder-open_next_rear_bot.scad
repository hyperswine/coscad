include <BOSL2/std.scad>

difference() {
  difference() {
    difference() {
      difference() {
        union() {
          union() {
            ycyl(r = 2.5, l = 36.6);
            union() {
              translate([0, 12.3, -2.5]) {
                cube([8, 6, 5]);
              }
              translate([0, -18.3, -2.5]) {
                cube([8, 6, 5]);
              }
            }
          }
          translate([6, -18.3, -2.5]) {
            cube([11.9, 36.6, 5]);
          }
        }
        translate([8.9, -6.7, -0.5]) {
          cube([20, 13.4, 3.2]);
        }
      }
      translate([13.9, -8.5, -0.5]) {
        cube([20, 17, 3.2]);
      }
    }
    translate([11.4, -6.7, -2.7]) {
      cube([20, 13.4, 2.3]);
    }
  }
  translate([16.4, -8.5, -2.7]) {
    cube([20, 17, 2.3]);
  }
}
$fn = 50;