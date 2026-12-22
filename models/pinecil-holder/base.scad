include <BOSL2/std.scad>

difference() {
  difference() {
    difference() {
      union() {
        union() {
          difference() {
            difference() {
              union() {
                union() {
                  union() {
                    union() {
                      union() {
                        union() {
                          translate([-12, 19, 0]) {
                            cube([154, 6, 6]);
                          }
                          translate([-12, -25, 0]) {
                            cube([154, 6, 6]);
                          }
                        }
                        translate([-12, -19, 0]) {
                          cube([10, 38, 2.6]);
                        }
                      }
                      translate([70, -19, 0]) {
                        cube([15.26, 38, 2.6]);
                      }
                    }
                    translate([136, -19, 0]) {
                      cube([6, 38, 2.6]);
                    }
                  }
                  translate([0, 0, 3.8]) {
                    intersection() {
                      union() {
                        rotate([0, -110, 0]) {
                          translate([-12, 12.3, 2.5]) {
                            cube([24, 6.7, 12]);
                          }
                        }
                        rotate([0, -110, 0]) {
                          translate([-12, -19, 2.5]) {
                            cube([24, 6.7, 12]);
                          }
                        }
                      }
                      translate([-10, -19, -3.8]) {
                        cube([10, 38, 8]);
                      }
                    }
                  }
                }
                translate([87.26, 0, 3.8]) {
                  intersection() {
                    union() {
                      rotate([0, -110, 0]) {
                        translate([-12, 12.3, 2.5]) {
                          cube([24, 6.7, 12]);
                        }
                      }
                      rotate([0, -110, 0]) {
                        translate([-12, -19, 2.5]) {
                          cube([24, 6.7, 12]);
                        }
                      }
                    }
                    translate([-10, -19, -3.8]) {
                      cube([10, 38, 8]);
                    }
                  }
                }
              }
              translate([0, 0, 3.8]) {
                ycyl(r = 2.9, l = 38);
              }
            }
            translate([87.26, 0, 3.8]) {
              ycyl(r = 2.9, l = 38);
            }
          }
          translate([0, 0, 3.8]) {
            union() {
              ycyl(r = 4.2, l = 23.4);
              translate([-2, -11.7, -3.8]) {
                cube([4.6, 23.4, 0.9]);
              }
            }
          }
        }
        translate([87.26, 0, 0]) {
          translate([0, 0, 3.8]) {
            union() {
              ycyl(r = 4.2, l = 23.4);
              translate([-2, -11.7, -3.8]) {
                cube([4.6, 23.4, 0.9]);
              }
            }
          }
        }
      }
      translate([0, 0, 3.8]) {
        union() {
          ycyl(r = 2.65, l = 30);
          translate([-2, -15, 0]) {
            cube([4, 30, 6]);
          }
        }
      }
    }
    translate([87.26, 0, 3.8]) {
      union() {
        ycyl(r = 2.65, l = 30);
        translate([-2, -15, 0]) {
          cube([4, 30, 6]);
        }
      }
    }
  }
  translate([-20, -40, -4]) {
    cube([200, 80, 4]);
  }
}
$fn = 50;