include <BOSL2/std.scad>

translate([0, 0, -0.4]) {
  difference() {
    difference() {
      difference() {
        union() {
          union() {
            translate([0, 0, 4.2]) {
              xcyl(r = 4.2, l = 23.4);
            }
            translate([-11.7, -36, 0]) {
              cube([23.4, 34, 3]);
            }
          }
          translate([-11.7, -2, 0.4]) {
            cube([23.4, 4.6, 0.9]);
          }
        }
        translate([0, 0, 4.2]) {
          xcyl(r = 2.7, l = 30);
        }
      }
      translate([0, 0, 4.2]) {
        translate([0, 0, 3]) {
          cuboid([30, 5.4, 6]);
        }
      }
    }
    cuboid([40, 80, 0.8]);
  }
}
$fn = 50;