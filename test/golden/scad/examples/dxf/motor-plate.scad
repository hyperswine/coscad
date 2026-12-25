include <BOSL2/std.scad>

difference() {
  difference() {
    difference() {
      difference() {
        difference() {
          cuboid([90, 70, 6]);
          zcyl(r = 11.5, l = 20);
        }
        translate([-15.5, -15.5, 0]) {
          union() {
            zcyl(r = 1.75, l = 20);
            translate([31, 0, 0]) {
              zcyl(r = 1.75, l = 20);
            }
            translate([0, 31, 0]) {
              zcyl(r = 1.75, l = 20);
            }
            translate([31, 31, 0]) {
              zcyl(r = 1.75, l = 20);
            }
          }
        }
      }
      translate([-36, 0, 0]) {
        hull() {
          translate([0, -6, 0]) {
            zcyl(r = 2.25, l = 20);
          }
          translate([0, 6, 0]) {
            zcyl(r = 2.25, l = 20);
          }
        }
      }
    }
    translate([36, 0, 0]) {
      hull() {
        translate([0, -6, 0]) {
          zcyl(r = 2.25, l = 20);
        }
        translate([0, 6, 0]) {
          zcyl(r = 2.25, l = 20);
        }
      }
    }
  }
  translate([0, 0, 1.5]) {
    zcyl(r = 14, l = 3);
  }
}
$fn = 50;