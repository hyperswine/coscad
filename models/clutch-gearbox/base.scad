include <BOSL2/std.scad>

union() {
  union() {
    union() {
      translate([-28, -42, 0]) {
        cube([146, 78, 3]);
      }
      union() {
        union() {
          translate([0, 0, 3]) {
            cylinder(h = 1, r = 7);
          }
          translate([33.95, 0, 3]) {
            cylinder(h = 1, r = 7);
          }
        }
        translate([82.9, 0, 3]) {
          cylinder(h = 1, r = 7);
        }
      }
    }
    union() {
      union() {
        translate([0, 0, 0]) {
          difference() {
            difference() {
              union() {
                union() {
                  cylinder(h = 33.8, r = 5);
                  translate([0, 0, 33.8]) {
                    cylinder(h = 0.75, r1 = 5, r2 = 5.75);
                  }
                }
                translate([0, 0, 34.5]) {
                  cylinder(h = 1.6, r1 = 5.75, r2 = 4.6);
                }
              }
              translate([0, 0, 1]) {
                cylinder(h = 38.8, r = 3);
              }
            }
            translate([-0.8, -6, 1]) {
              cube([1.6, 12, 38.8]);
            }
          }
        }
        translate([33.95, 0, 0]) {
          difference() {
            difference() {
              union() {
                union() {
                  cylinder(h = 9.6, r = 5);
                  translate([0, 0, 9.6]) {
                    cylinder(h = 0.75, r1 = 5, r2 = 5.75);
                  }
                }
                translate([0, 0, 10.3]) {
                  cylinder(h = 1.6, r1 = 5.75, r2 = 4.6);
                }
              }
              translate([0, 0, 1]) {
                cylinder(h = 14.6, r = 3);
              }
            }
            translate([-0.8, -6, 1]) {
              cube([1.6, 12, 14.6]);
            }
          }
        }
      }
      translate([82.9, 0, 0]) {
        difference() {
          difference() {
            union() {
              union() {
                cylinder(h = 9.6, r = 5);
                translate([0, 0, 9.6]) {
                  cylinder(h = 0.75, r1 = 5, r2 = 5.75);
                }
              }
              translate([0, 0, 10.3]) {
                cylinder(h = 1.6, r1 = 5.75, r2 = 4.6);
              }
            }
            translate([0, 0, 1]) {
              cylinder(h = 14.6, r = 3);
            }
          }
          translate([-0.8, -6, 1]) {
            cube([1.6, 12, 14.6]);
          }
        }
      }
    }
  }
  difference() {
    difference() {
      translate([-4, -34, 0]) {
        cube([8, 8, 35]);
      }
      translate([0, -34, 20.65]) {
        rotate([45, 0, 0]) {
          cuboid([10, 1.27, 1.27]);
        }
      }
    }
    translate([0, -34, 23.65]) {
      rotate([45, 0, 0]) {
        cuboid([10, 1.27, 1.27]);
      }
    }
  }
}
$fn = 50;