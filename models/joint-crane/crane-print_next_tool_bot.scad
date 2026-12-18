include <BOSL2/std.scad>

difference() {
  union() {
    union() {
      union() {
        cylinder(h = 3, r = 15);
        cylinder(h = 16.5, r = 10);
      }
      translate([0, 2, 0]) {
        rotate([90, 0, 0]) {
          linear_extrude(height = 4) {
            polygon(points = [[9.9, 11.3], [10.9, 11.3], [11.5, 11.9], [11.5, 15.3], [9.9, 15.3]]);
          }
        }
      }
    }
    rotate([0, 0, 180]) {
      translate([0, 2, 0]) {
        rotate([90, 0, 0]) {
          linear_extrude(height = 4) {
            polygon(points = [[9.9, 11.3], [10.9, 11.3], [11.5, 11.9], [11.5, 15.3], [9.9, 15.3]]);
          }
        }
      }
    }
  }
  cuboid([12.6, 6.6, 60]);
}
$fn = 50;