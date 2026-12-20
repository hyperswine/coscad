include <BOSL2/std.scad>

union() {
  union() {
    union() {
      union() {
        union() {
          union() {
            union() {
              union() {
                union() {
                  union() {
                    translate([-48, -48, 0]) {
                      cube([104, 86, 3]);
                    }
                    translate([-150, 36, 0]) {
                      cube([250, 24, 3]);
                    }
                  }
                  translate([-150, -40, 0]) {
                    cube([10, 100, 3]);
                  }
                }
                translate([90, -40, 0]) {
                  cube([10, 100, 3]);
                }
              }
              translate([-150, 39.85, 0]) {
                cube([250, 7, 48.45]);
              }
            }
            translate([-150, 0, 0]) {
              rotate([0, 0, 90]) {
                rotate([90, 0, 0]) {
                  linear_extrude(height = 250) {
                    polygon(points = [[41.65, 48.4], [45.05, 48.4], [45.05, 48.75], [46.25, 49.95], [40.45, 49.95], [41.65, 48.75]]);
                  }
                }
              }
            }
          }
          cylinder(h = 4, r = 10);
        }
        difference() {
          union() {
            cylinder(h = 56.9, r = 6);
            union() {
              translate([0, 0, 56.8]) {
                cylinder(h = 0.95, r1 = 6, r2 = 6.95);
              }
              translate([0, 0, 57.7]) {
                cylinder(h = 1.4, r1 = 6.9, r2 = 5.5);
              }
            }
          }
          translate([0, 0, 46.1]) {
            cuboid([2, 20, 28]);
          }
        }
      }
      union() {
        union() {
          union() {
            translate([33, -7, 0]) {
              cube([14, 7.6, 4]);
            }
            translate([35.5, -10, 0]) {
              cube([14.5, 2.8, 11]);
            }
          }
          translate([36, 0.8, 0]) {
            cube([14, 3, 11]);
          }
        }
        translate([47.2, -10, 0]) {
          cube([2.8, 13.8, 11]);
        }
      }
    }
    translate([-12, 50.8, 0]) {
      cube([10, 5.2, 56.75]);
    }
  }
  union() {
    union() {
      union() {
        translate([-1, 51, 0]) {
          cube([14.5, 3, 58]);
        }
        translate([-1, 0, 0]) {
          rotate([0, 0, 90]) {
            rotate([90, 0, 0]) {
              linear_extrude(height = 14.5) {
                polygon(points = [[53.5, 54.5], [53.5, 62], [57, 62], [57, 58]]);
              }
            }
          }
        }
      }
      translate([0, 0, 49.5]) {
        linear_extrude(height = 7) {
          polygon(points = [[9.5, 51.5], [9.5, 49.2], [10.5, 49.2], [12.8, 51.5]]);
        }
      }
    }
    translate([0, 0, 49.5]) {
      linear_extrude(height = 7) {
        polygon(points = [[2, 51.5], [2, 49.2], [1, 49.2], [-1.3, 51.5]]);
      }
    }
  }
}
$fn = 50;