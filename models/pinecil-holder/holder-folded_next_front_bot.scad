include <BOSL2/std.scad>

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
          cube([41.75, 36.6, 5]);
        }
      }
      translate([38.74, -6.7, -3]) {
        cube([20, 13.4, 6]);
      }
    }
    translate([43.74, -8.5, -3]) {
      cube([20, 17, 6]);
    }
  }
  translate([12, -10, -3]) {
    cube([20, 20, 6]);
  }
}
$fn = 50;