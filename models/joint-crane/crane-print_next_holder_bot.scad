difference() {
  difference() {
    difference() {
      union() {
        cylinder(h = 22, r = 15);
        translate([0, 0, 22]) {
          cylinder(h = 10, r1 = 15, r2 = 5);
        }
      }
      union() {
        union() {
          translate([0, 0, -1]) {
            cylinder(h = 22, r = 10.2);
          }
          translate([0, 0, 21]) {
            cylinder(h = 8.6, r1 = 10.2, r2 = 1.6);
          }
        }
        translate([0, 0, 20]) {
          cylinder(h = 20, r = 1.6);
        }
      }
    }
    union() {
      union() {
        translate([9, -2.3, 0]) {
          cube([2.9, 4.6, 12.6]);
        }
        intersection() {
          translate([0, 0, -5]) {
            cylinder(h = 30, r = 11.9);
          }
          translate([0, 0, 8]) {
            linear_extrude(height = 4.6) {
              polygon(points = [[0, 0], [19.56, -4.16], [17.32, 10], [6.18, 19.02]]);
            }
          }
        }
      }
      rotate([0, 0, 60]) {
        translate([9, -2.3, 6.8]) {
          cube([2.9, 4.6, 1.4]);
        }
      }
    }
  }
  rotate([0, 0, 180]) {
    union() {
      union() {
        translate([9, -2.3, 0]) {
          cube([2.9, 4.6, 12.6]);
        }
        intersection() {
          translate([0, 0, -5]) {
            cylinder(h = 30, r = 11.9);
          }
          translate([0, 0, 8]) {
            linear_extrude(height = 4.6) {
              polygon(points = [[0, 0], [19.56, -4.16], [17.32, 10], [6.18, 19.02]]);
            }
          }
        }
      }
      rotate([0, 0, 60]) {
        translate([9, -2.3, 6.8]) {
          cube([2.9, 4.6, 1.4]);
        }
      }
    }
  }
}
$fn = 50;