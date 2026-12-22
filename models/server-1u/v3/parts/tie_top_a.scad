difference() {
  union() {
    union() {
      union() {
        union() {
          translate([0, 0, -2]) {
            cube([210, 4, 27]);
          }
          translate([0, 0, 21]) {
            cube([210, 20, 4]);
          }
        }
        union() {
          translate([0, 0, -2]) {
            cube([20, 20, 27]);
          }
          translate([180, 0, -2]) {
            cube([30, 20, 27]);
          }
        }
      }
      translate([0, 20, 0]) {
        rotate([90, 0, 0]) {
          linear_extrude(height = 20) {
            polygon(points = [[209.9, 6.5], [220, 3.5], [220, 19.5], [209.9, 16.5]]);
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