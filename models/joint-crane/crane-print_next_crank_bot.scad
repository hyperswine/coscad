include <BOSL2/std.scad>

difference() {
  union() {
    union() {
      hull() {
        cylinder(h = 8, r = 8);
        translate([30, 0, 0]) {
          cylinder(h = 8, r = 7.5);
        }
      }
      translate([0, 0, 0]) {
        cylinder(h = 15, r = 6.5);
      }
    }
    difference() {
      difference() {
        union() {
          cylinder(h = 45.4, r = 4);
          translate([0, 0, 45.4]) {
            cylinder(h = 0.6, r1 = 4, r2 = 3.4);
          }
        }
        translate([0, 0, 41.7]) {
          translate([0, 0, 1.4]) {
            tube(h = 2.8, or = 8, ir = 3);
          }
        }
      }
      translate([8, 0, 20.3]) {
        translate([0, 0, 20]) {
          cuboid([10, 20, 40]);
        }
      }
    }
  }
  translate([30, 0, 0]) {
    union() {
      difference() {
        translate([0, 0, -2]) {
          cylinder(h = 12, r = 4.25);
        }
        union() {
          union() {
            translate([4.4, 0, 0]) {
              cylinder(h = 7.2, r = 0.6);
            }
            rotate([0, 0, 120]) {
              translate([4.4, 0, 0]) {
                cylinder(h = 7.2, r = 0.6);
              }
            }
          }
          rotate([0, 0, 240]) {
            translate([4.4, 0, 0]) {
              cylinder(h = 7.2, r = 0.6);
            }
          }
        }
      }
      cylinder(h = 0.7, r1 = 4.85, r2 = 4.25);
    }
  }
}
$fn = 50;