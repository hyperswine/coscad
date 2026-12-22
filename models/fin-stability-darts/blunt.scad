difference() {
  union() {
    cylinder(h = 160, r = 12);
    union() {
      union() {
        union() {
          rotate([90, 0, 0]) {
            hull() {
              translate([0, 0, -0.8]) {
                linear_extrude(height = 1.6) {
                  polygon(points = [[11, 0], [40, 0], [40, 22], [11, 50]]);
                }
              }
              translate([0, 0, -2]) {
                linear_extrude(height = 4) {
                  polygon(points = [[11, 0], [12.5, 0], [12.5, 48.5], [11, 50]]);
                }
              }
            }
          }
          rotate([0, 0, 90]) {
            rotate([90, 0, 0]) {
              hull() {
                translate([0, 0, -0.8]) {
                  linear_extrude(height = 1.6) {
                    polygon(points = [[11, 0], [40, 0], [40, 22], [11, 50]]);
                  }
                }
                translate([0, 0, -2]) {
                  linear_extrude(height = 4) {
                    polygon(points = [[11, 0], [12.5, 0], [12.5, 48.5], [11, 50]]);
                  }
                }
              }
            }
          }
        }
        rotate([0, 0, 180]) {
          rotate([90, 0, 0]) {
            hull() {
              translate([0, 0, -0.8]) {
                linear_extrude(height = 1.6) {
                  polygon(points = [[11, 0], [40, 0], [40, 22], [11, 50]]);
                }
              }
              translate([0, 0, -2]) {
                linear_extrude(height = 4) {
                  polygon(points = [[11, 0], [12.5, 0], [12.5, 48.5], [11, 50]]);
                }
              }
            }
          }
        }
      }
      rotate([0, 0, 270]) {
        rotate([90, 0, 0]) {
          hull() {
            translate([0, 0, -0.8]) {
              linear_extrude(height = 1.6) {
                polygon(points = [[11, 0], [40, 0], [40, 22], [11, 50]]);
              }
            }
            translate([0, 0, -2]) {
              linear_extrude(height = 4) {
                polygon(points = [[11, 0], [12.5, 0], [12.5, 48.5], [11, 50]]);
              }
            }
          }
        }
      }
    }
  }
  rotate_extrude(angle = 360) {
    polygon(points = [[0, 2], [10, 2], [10, 140], [0, 150]]);
  }
}
$fn = 50;