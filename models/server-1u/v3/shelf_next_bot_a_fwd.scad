difference() {
  union() {
    union() {
      union() {
        union() {
          translate([0, 0, -8]) {
            cube([210, 4, 27]);
          }
          translate([0, 0, -8]) {
            cube([210, 20, 4]);
          }
        }
        union() {
          translate([0, 0, -8]) {
            cube([20, 20, 27]);
          }
          translate([180, 0, -8]) {
            cube([30, 20, 27]);
          }
        }
      }
      translate([0, 20, 0]) {
        rotate([90, 0, 0]) {
          linear_extrude(height = 20) {
            polygon(points = [[209.9, 0.5], [220, -2.5], [220, 13.5], [209.9, 10.5]]);
          }
        }
      }
    }
    translate([-24, 4, 0]) {
      cube([24.1, 12, 15]);
    }
  }
  translate([0, 13, 0]) {
    rotate([90, 0, 0]) {
      linear_extrude(height = 6) {
        polygon(points = [[-11, -1], [-16.583, -1], [-18.083, 16], [-11, 16]]);
      }
    }
  }
}
$fn = 50;