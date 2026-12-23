include <BOSL2/std.scad>

translate([-120, 0, 0]) {
  difference() {
    difference() {
      union() {
        union() {
          translate([0, -23, 0]) {
            cube([240, 46, 6]);
          }
          union() {
            translate([0, 20, 0]) {
              cube([240, 3, 9]);
            }
            translate([0, -23, 0]) {
              cube([240, 3, 9]);
            }
          }
        }
        intersection() {
          union() {
            union() {
              union() {
                union() {
                  translate([25, 0, 3]) {
                    ycyl(r = 6, l = 40);
                  }
                  translate([52, 0, 1]) {
                    ycyl(r = 10, l = 40);
                  }
                }
                union() {
                  translate([75, 0, 4.5]) {
                    ycyl(r = 3, l = 40);
                  }
                  translate([82, 0, 4.5]) {
                    ycyl(r = 3, l = 40);
                  }
                  translate([89, 0, 4.5]) {
                    ycyl(r = 3, l = 40);
                  }
                  translate([96, 0, 4.5]) {
                    ycyl(r = 3, l = 40);
                  }
                  translate([103, 0, 4.5]) {
                    ycyl(r = 3, l = 40);
                  }
                  translate([110, 0, 4.5]) {
                    ycyl(r = 3, l = 40);
                  }
                }
              }
              hull() {
                translate([122, -20, 6]) {
                  cube([1.0e-2, 40, 1.0e-2]);
                }
                translate([140, -20, 6]) {
                  cube([12, 40, 4]);
                }
              }
            }
            union() {
              union() {
                translate([204, -16, 4]) {
                  sphere(4);
                }
                translate([204, -8, 4]) {
                  sphere(4);
                }
                translate([204, 0, 4]) {
                  sphere(4);
                }
                translate([204, 8, 4]) {
                  sphere(4);
                }
                translate([204, 16, 4]) {
                  sphere(4);
                }
              }
              union() {
                translate([212, -16, 4]) {
                  sphere(4);
                }
                translate([212, -8, 4]) {
                  sphere(4);
                }
                translate([212, 0, 4]) {
                  sphere(4);
                }
                translate([212, 8, 4]) {
                  sphere(4);
                }
                translate([212, 16, 4]) {
                  sphere(4);
                }
              }
              union() {
                translate([220, -16, 4]) {
                  sphere(4);
                }
                translate([220, -8, 4]) {
                  sphere(4);
                }
                translate([220, 0, 4]) {
                  sphere(4);
                }
                translate([220, 8, 4]) {
                  sphere(4);
                }
                translate([220, 16, 4]) {
                  sphere(4);
                }
              }
              union() {
                translate([228, -16, 4]) {
                  sphere(4);
                }
                translate([228, -8, 4]) {
                  sphere(4);
                }
                translate([228, 0, 4]) {
                  sphere(4);
                }
                translate([228, 8, 4]) {
                  sphere(4);
                }
                translate([228, 16, 4]) {
                  sphere(4);
                }
              }
              union() {
                translate([236, -16, 4]) {
                  sphere(4);
                }
                translate([236, -8, 4]) {
                  sphere(4);
                }
                translate([236, 0, 4]) {
                  sphere(4);
                }
                translate([236, 8, 4]) {
                  sphere(4);
                }
                translate([236, 16, 4]) {
                  sphere(4);
                }
              }
            }
          }
          translate([0, -20, 5]) {
            cube([240, 40, 30]);
          }
        }
      }
      translate([170, 0, 13]) {
        sphere(10);
      }
    }
    translate([187, -20, 3]) {
      cube([7, 40, 4]);
    }
  }
}
$fn = 50;