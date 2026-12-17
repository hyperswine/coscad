include <BOSL2/std.scad>

difference() {
  difference() {
    translate([0, 0, 6]) {
      cuboid([40, 24, 12]);
    }
    translate([-10, 0, 0]) {
      difference() {
        union() {
          translate([0, 0, 2]) {
            cylinder(h = 11, r = 4.25);
          }
          translate([0, 0, 11.4]) {
            cylinder(h = 0.6, r1 = 4.25, r2 = 4.85);
          }
        }
        union() {
          union() {
            translate([4.45, 0, 2]) {
              cylinder(h = 9, r = 0.6);
            }
            rotate([0, 0, 120]) {
              translate([4.45, 0, 2]) {
                cylinder(h = 9, r = 0.6);
              }
            }
          }
          rotate([0, 0, 240]) {
            translate([4.45, 0, 2]) {
              cylinder(h = 9, r = 0.6);
            }
          }
        }
      }
    }
  }
  translate([10, 0, 0]) {
    difference() {
      union() {
        translate([0, 0, 2]) {
          cylinder(h = 11, r = 4.25);
        }
        translate([0, 0, 11.4]) {
          cylinder(h = 0.6, r1 = 4.25, r2 = 4.85);
        }
      }
      union() {
        union() {
          translate([4.35, 0, 2]) {
            cylinder(h = 9, r = 0.6);
          }
          rotate([0, 0, 120]) {
            translate([4.35, 0, 2]) {
              cylinder(h = 9, r = 0.6);
            }
          }
        }
        rotate([0, 0, 240]) {
          translate([4.35, 0, 2]) {
            cylinder(h = 9, r = 0.6);
          }
        }
      }
    }
  }
}
$fn = 50;