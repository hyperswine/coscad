include <BOSL2/std.scad>

union() {
  union() {
    cuboid([40, 40, 4]);
    translate([0, 0, 10]) {
      union() {
        translate([-18, 0, 0]) {
          cuboid([2, 40, 16]);
        }
        translate([6, 0, 0]) {
          translate([-18, 0, 0]) {
            cuboid([2, 40, 16]);
          }
        }
        translate([12, 0, 0]) {
          translate([-18, 0, 0]) {
            cuboid([2, 40, 16]);
          }
        }
        translate([18, 0, 0]) {
          translate([-18, 0, 0]) {
            cuboid([2, 40, 16]);
          }
        }
        translate([24, 0, 0]) {
          translate([-18, 0, 0]) {
            cuboid([2, 40, 16]);
          }
        }
        translate([30, 0, 0]) {
          translate([-18, 0, 0]) {
            cuboid([2, 40, 16]);
          }
        }
        translate([36, 0, 0]) {
          translate([-18, 0, 0]) {
            cuboid([2, 40, 16]);
          }
        }
      }
    }
  }
  translate([0, 0, -2.5]) {
    cuboid([12, 12, 1]);
  }
}
$fn = 50;