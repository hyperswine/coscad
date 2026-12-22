include <BOSL2/std.scad>

difference() {
  difference() {
    difference() {
      difference() {
        difference() {
          difference() {
            difference() {
              difference() {
                difference() {
                  difference() {
                    union() {
                      translate([0, -8, 0]) {
                        cube([131, 16, 19]);
                      }
                      union() {
                        translate([45, -14, 0]) {
                          cube([2, 28, 25]);
                        }
                        translate([67, -14, 0]) {
                          cube([2, 28, 25]);
                        }
                      }
                    }
                    translate([47, -9, 0]) {
                      cube([20, 18, 3]);
                    }
                  }
                  translate([64, 0, 11]) {
                    xcyl(r = 6, l = 130);
                  }
                }
                translate([-1, -4.25, 11]) {
                  cube([46, 8.5, 10]);
                }
              }
              translate([69, -4.25, 11]) {
                cube([60, 8.5, 10]);
              }
            }
            translate([39, 0, 11]) {
              ycyl(r = 1.6, l = 18);
            }
          }
          translate([29, 0, 11]) {
            ycyl(r = 1.6, l = 18);
          }
        }
        translate([75, 0, 11]) {
          ycyl(r = 1.6, l = 18);
        }
      }
      translate([44, -0.7, 19]) {
        cube([4, 1.4, 8]);
      }
    }
    translate([66, -0.7, 19]) {
      cube([4, 1.4, 8]);
    }
  }
  translate([130, 0, 11]) {
    xcyl(r = 2, l = 4);
  }
}
$fn = 50;