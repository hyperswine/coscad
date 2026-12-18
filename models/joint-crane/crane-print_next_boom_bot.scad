difference() {
  difference() {
    difference() {
      difference() {
        difference() {
          difference() {
            difference() {
              union() {
                union() {
                  linear_extrude(height = 15.2) {
                    polygon(points = [[-32, -8], [20, -8], [70, -6.2], [70, 6.2], [20, 8], [-32, 8]]);
                  }
                  translate([-32, 0, 0]) {
                    cylinder(h = 15.2, r = 8);
                  }
                }
                linear_extrude(height = 6.2) {
                  polygon(points = [[62, -6.4], [72, -6.2], [96, -17], [112, -13], [112, -3], [72, 6.2], [62, 6.4]]);
                }
              }
              union() {
                translate([0, 0, -5]) {
                  cylinder(h = 40, r = 4.15);
                }
                translate([-32, 0, -5]) {
                  cylinder(h = 40, r = 4.15);
                }
              }
            }
            translate([0, 0, -5]) {
              linear_extrude(height = 40) {
                polygon(points = [[12, -4.8], [30, -4.4], [12, 4.6]]);
              }
            }
          }
          translate([0, 0, -5]) {
            linear_extrude(height = 40) {
              polygon(points = [[17, 4.8], [35, 4.2], [35, -4]]);
            }
          }
        }
        translate([0, 0, -5]) {
          linear_extrude(height = 40) {
            polygon(points = [[40, -3.9], [57, -3.4], [40, 3.6]]);
          }
        }
      }
      translate([0, 0, -5]) {
        linear_extrude(height = 40) {
          polygon(points = [[45, 3.7], [62, 3.2], [62, -3]]);
        }
      }
    }
    translate([0, 0, -5]) {
      linear_extrude(height = 40) {
        polygon(points = [[-24, -4.8], [-9, -4.8], [-9, 4.8], [-24, 4.8]]);
      }
    }
  }
  translate([104, -9, 0]) {
    union() {
      difference() {
        translate([0, 0, -1]) {
          cylinder(h = 8, r = 4.25);
        }
        union() {
          union() {
            translate([4.4, 0, 0]) {
              cylinder(h = 5.4, r = 0.6);
            }
            rotate([0, 0, 120]) {
              translate([4.4, 0, 0]) {
                cylinder(h = 5.4, r = 0.6);
              }
            }
          }
          rotate([0, 0, 240]) {
            translate([4.4, 0, 0]) {
              cylinder(h = 5.4, r = 0.6);
            }
          }
        }
      }
      translate([0, 0, 5.6]) {
        cylinder(h = 0.7, r1 = 4.25, r2 = 4.85);
      }
    }
  }
}
$fn = 50;