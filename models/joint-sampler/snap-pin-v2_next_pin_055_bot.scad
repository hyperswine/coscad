include <BOSL2/std.scad>

intersection() {
  difference() {
    union() {
      union() {
        translate([-1, 0, 0]) {
          xcyl(r = 5.5, l = 2);
        }
        translate([3.6, 0, 0]) {
          xcyl(r = 3, l = 9.2);
        }
      }
      translate([8.2, 0, 0]) {
        rotate([0, 90, 0]) {
          cylinder(h = 3.5, r1 = 3.75, r2 = 2.6);
        }
      }
    }
    translate([6.35, 0, 0]) {
      cuboid([11.7, 2.4, 20]);
    }
  }
  cuboid([40, 20, 4.8]);
}
$fn = 50;