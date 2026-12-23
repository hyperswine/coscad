include <BOSL2/std.scad>

translate([-60, -50, 0]) {
  intersection() {
    translate([0, 100, 0]) {
      rotate([90, 0, 0]) {
        linear_extrude(height = 100) {
          polygon(points = [[0, 0], [0.6, 2.4], [3, 4.6], [8, 7.2], [15, 9.8], [25, 12.2], [36, 13.5], [48, 13.8], [60, 13.1], [72, 11.6], [84, 9.4], [96, 6.7], [108, 3.7], [120, 0.9], [120, 0]]);
        }
      }
    }
    union() {
      union() {
        difference() {
          union() {
            translate([0, 0, 0]) {
              cube([120, 1.2, 20]);
            }
            translate([0, 24.7, 0]) {
              cube([120, 1.2, 20]);
            }
            translate([0, 49.4, 0]) {
              cube([120, 1.2, 20]);
            }
            translate([0, 74.1, 0]) {
              cube([120, 1.2, 20]);
            }
            translate([0, 98.8, 0]) {
              cube([120, 1.2, 20]);
            }
          }
          union() {
            union() {
              translate([20, 0, 5.2]) {
                ycyl(r = 3, l = 300);
              }
              translate([57, 0, 6.6]) {
                ycyl(r = 4, l = 300);
              }
            }
            translate([96, 0, 3.4]) {
              ycyl(r = 2.4, l = 300);
            }
          }
        }
        union() {
          translate([35.2, 0, 0]) {
            cube([1.6, 100, 20]);
          }
          translate([79.2, 0, 0]) {
            cube([1.6, 100, 20]);
          }
        }
      }
      union() {
        cube([5, 100, 20]);
        translate([111, 0, 0]) {
          cube([9, 100, 20]);
        }
      }
    }
  }
}
$fn = 50;