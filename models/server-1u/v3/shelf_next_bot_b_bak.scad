difference() {
  difference() {
    union() {
      union() {
        union() {
          translate([0, 16, -8]) {
            cube([216, 4, 27]);
          }
          translate([0, 0, -8]) {
            cube([216, 20, 4]);
          }
        }
        union() {
          translate([0, 0, -8]) {
            cube([20, 20, 27]);
          }
          translate([186, 0, -8]) {
            cube([30, 20, 27]);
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
  translate([0, 21, 0]) {
    rotate([90, 0, 0]) {
      linear_extrude(height = 22) {
        offset(r = 0.25) {
          polygon(points = [[217, 0.5], [216, 0.5], [206, -2.5], [206, 13.5], [216, 10.5], [217, 10.5]]);
        }
      }
    }
  }
}
$fn = 50;