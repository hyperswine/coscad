include <BOSL2/std.scad>

difference() {
  difference() {
    translate([0, 0, 7]) {
      tube(h = 14, or = 15, ir = 10.2);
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