include <BOSL2/std.scad>

union() {
  difference() {
    difference() {
      difference() {
        union() {
          union() {
            union() {
              intersection() {
                translate([0, 0, 1.7]) {
                  tube(h = 3.4, or = 19, ir = 13.75);
                }
                translate([-20, -20, 0]) {
                  cube([40, 20, 3.4]);
                }
              }
              translate([-5, -24, 0]) {
                cube([10, 9.5, 3.4]);
              }
            }
            translate([-8, -38, 0]) {
              cube([16, 16, 12]);
            }
          }
          translate([-26, -34, 0]) {
            cube([18, 8, 3.4]);
          }
        }
        translate([-4.2, -34.2, -5]) {
          cube([8.4, 8.4, 30]);
        }
      }
      union() {
        translate([-4, -38.5, -1]) {
          cube([1, 4, 10]);
        }
        translate([3, -38.5, -1]) {
          cube([1, 4, 10]);
        }
      }
    }
    translate([-3, -38.3, -1]) {
      cube([6, 2.5, 10]);
    }
  }
  translate([0, -34.2, 1.5]) {
    rotate([45, 0, 0]) {
      cuboid([6, 0.85, 0.85]);
    }
  }
}
$fn = 50;