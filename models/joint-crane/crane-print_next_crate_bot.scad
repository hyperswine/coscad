include <BOSL2/std.scad>

difference() {
  union() {
    difference() {
      translate([0, 2.5, 0]) {
        rotate([90, 0, 0]) {
          linear_extrude(height = 5) {
            polygon(points = [[-13, 0], [13, 0], [13, 18], [5, 38], [-5, 38], [-13, 18]]);
          }
        }
      }
      translate([-11, -10, 2]) {
        cube([22, 20, 16]);
      }
    }
    difference() {
      translate([0, 0, 9]) {
        cuboid([26, 26, 18]);
      }
      translate([0, 0, 2]) {
        translate([0, 0, 15]) {
          cuboid([22, 22, 30]);
        }
      }
    }
  }
  translate([0, 0, 25]) {
    ycyl(r = 8, l = 20);
  }
}
$fn = 50;