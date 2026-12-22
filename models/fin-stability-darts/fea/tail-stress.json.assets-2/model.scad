intersection() {
  difference() {
    union() {
      rotate_extrude(angle = 360) {
        polygon(points = [[0, 0], [8, 0], [12, 20], [12, 120], [11.89, 124], [11.56, 128], [11, 132], [10.22, 136], [9.19, 140], [7.92, 144], [6.39, 148], [4.57, 152], [3.9, 154], [2.8, 155.8], [1.5, 156.8], [0, 157]]);
      }
      union() {
        union() {
          union() {
            rotate([90, 0, 0]) {
              hull() {
                translate([0, 0, -0.8]) {
                  linear_extrude(height = 1.6) {
                    polygon(points = [[7, 0], [40, 0], [40, 22], [11, 50], [11, 20]]);
                  }
                }
                translate([0, 0, -2]) {
                  linear_extrude(height = 4) {
                    polygon(points = [[7, 0], [12.5, 0], [12.5, 48.5], [11, 50], [11, 20]]);
                  }
                }
              }
            }
            rotate([0, 0, 90]) {
              rotate([90, 0, 0]) {
                hull() {
                  translate([0, 0, -0.8]) {
                    linear_extrude(height = 1.6) {
                      polygon(points = [[7, 0], [40, 0], [40, 22], [11, 50], [11, 20]]);
                    }
                  }
                  translate([0, 0, -2]) {
                    linear_extrude(height = 4) {
                      polygon(points = [[7, 0], [12.5, 0], [12.5, 48.5], [11, 50], [11, 20]]);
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
                    polygon(points = [[7, 0], [40, 0], [40, 22], [11, 50], [11, 20]]);
                  }
                }
                translate([0, 0, -2]) {
                  linear_extrude(height = 4) {
                    polygon(points = [[7, 0], [12.5, 0], [12.5, 48.5], [11, 50], [11, 20]]);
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
                  polygon(points = [[7, 0], [40, 0], [40, 22], [11, 50], [11, 20]]);
                }
              }
              translate([0, 0, -2]) {
                linear_extrude(height = 4) {
                  polygon(points = [[7, 0], [12.5, 0], [12.5, 48.5], [11, 50], [11, 20]]);
                }
              }
            }
          }
        }
      }
    }
    rotate_extrude(angle = 360) {
      polygon(points = [[0, 2], [6, 2], [10, 20], [10, 100], [0, 110]]);
    }
  }
  translate([-12, -12, 0]) {
    cube([52, 24, 60]);
  }
}
$fn = 50;