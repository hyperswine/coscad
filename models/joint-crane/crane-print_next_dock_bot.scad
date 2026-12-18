include <BOSL2/std.scad>

difference() {
  difference() {
    difference() {
      translate([55, -35, 0]) {
        cube([66, 70, 8]);
      }
      translate([55, 12, 0]) {
        translate([0, 0, 2]) {
          linear_extrude(height = 10) {
            offset(r = 0.15) {
              polygon(points = [[-12, -7], [0, -4], [12, -7], [12, 7], [0, 4], [-12, 7]]);
            }
          }
        }
      }
    }
    translate([55, -12, 0]) {
      translate([0, 0, 2]) {
        linear_extrude(height = 10) {
          offset(r = 0.15) {
            polygon(points = [[-12, -7], [0, -4], [12, -7], [12, 7], [0, 4], [-12, 7]]);
          }
        }
      }
    }
  }
  translate([101, 0, 6]) {
    translate([0, 0, 2]) {
      cuboid([26.8, 26.8, 4]);
    }
  }
}
$fn = 50;