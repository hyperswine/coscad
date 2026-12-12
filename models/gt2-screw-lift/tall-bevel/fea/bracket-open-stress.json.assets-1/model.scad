include <BOSL2/std.scad>

union() {
  union() {
    difference() {
      difference() {
        difference() {
          difference() {
            difference() {
              difference() {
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
                                    union() {
                                      union() {
                                        union() {
                                          union() {
                                            union() {
                                              union() {
                                                hull() {
                                                  translate([0, -5.2, 3.8]) {
                                                    cuboid([11.4, 22, 1.0e-2]);
                                                  }
                                                  translate([0, 0, 4.8]) {
                                                    translate([0, -5.2, 0]) {
                                                      cuboid([12.4, 23, 1.0e-2]);
                                                    }
                                                  }
                                                }
                                                hull() {
                                                  translate([0, 0, 4.8]) {
                                                    translate([0, -5.2, 0]) {
                                                      cuboid([12.4, 23, 1.0e-2]);
                                                    }
                                                  }
                                                  translate([0, 0, 18.3]) {
                                                    translate([0, -5.2, 0]) {
                                                      cuboid([12.4, 23, 1.0e-2]);
                                                    }
                                                  }
                                                }
                                              }
                                              hull() {
                                                translate([0, 0, 18.3]) {
                                                  translate([0, -5.2, 0]) {
                                                    cuboid([12.4, 23, 1.0e-2]);
                                                  }
                                                }
                                                translate([0, -3.7, 23.1]) {
                                                  cuboid([22, 26, 1.0e-2]);
                                                }
                                              }
                                            }
                                            translate([-11, -16.7, 23.1]) {
                                              cube([22, 26, 3.9]);
                                            }
                                          }
                                          translate([0, 0, 26.9]) {
                                            cylinder(h = 2.9, r = 11);
                                          }
                                        }
                                        translate([-6.2, 5, 19.9]) {
                                          cube([12.4, 6.8, 7.1]);
                                        }
                                      }
                                      hull() {
                                        translate([-6.2, 5, 18.4]) {
                                          cube([12.4, 1.3, 1.0e-2]);
                                        }
                                        translate([-6.2, 5, 19.9]) {
                                          cube([12.4, 2.8, 1.0e-2]);
                                        }
                                      }
                                    }
                                    hull() {
                                      translate([-6.2, 11.79, 18.4]) {
                                        cube([12.4, 1.0e-2, 1.0e-2]);
                                      }
                                      translate([-6.2, 10.3, 19.9]) {
                                        cube([12.4, 1.5, 1.0e-2]);
                                      }
                                    }
                                  }
                                  hull() {
                                    translate([-19, 11.79, 18.4]) {
                                      cube([38, 1.0e-2, 1.0e-2]);
                                    }
                                    translate([-19, 5, 25.2]) {
                                      cube([38, 6.8, 1.8]);
                                    }
                                  }
                                }
                                intersection() {
                                  translate([0, 0, 26.9]) {
                                    cylinder(h = 2.9, r = 14.3);
                                  }
                                  translate([-14.3, 5, 26.5]) {
                                    cube([28.6, 9.3, 4]);
                                  }
                                }
                              }
                              translate([-19, 11.8, 3.8]) {
                                cube([38, 2.5, 23.2]);
                              }
                            }
                            translate([-19, 11.8, 3.8]) {
                              cube([38, 12.5, 4]);
                            }
                          }
                          translate([-19, 11.8, 3.8]) {
                            cube([5.4, 12.5, 22.2]);
                          }
                        }
                        translate([13.6, 11.8, 3.8]) {
                          cube([5.4, 12.5, 22.2]);
                        }
                      }
                      translate([-13.7, 11.8, 3.8]) {
                        cube([3.5, 3.7, 22.2]);
                      }
                    }
                    translate([10.2, 11.8, 3.8]) {
                      cube([3.5, 3.7, 22.2]);
                    }
                  }
                  translate([-19, 24.3, 3.8]) {
                    cube([38, 14, 29.2]);
                  }
                }
                translate([0, 0, 11.9]) {
                  cylinder(h = 20, r = 5.15);
                }
              }
              translate([0, 0, 26.9]) {
                cylinder(h = 2.95, r1 = 5.15, r2 = 8.1);
              }
            }
            translate([-20, -7.1, 21.8]) {
              cube([40, 3.5, 2.8]);
            }
          }
          translate([0, 31.3, 21.3]) {
            ycyl(r = 7.65, l = 20);
          }
        }
        translate([0, 24.29, 21.3]) {
          rotate([-90, 0, 0]) {
            cylinder(h = 1.18, r1 = 8.83, r2 = 7.65);
          }
        }
      }
      union() {
        union() {
          translate([-7.65, 23.3, 21.3]) {
            cube([15.3, 16, 14]);
          }
          hull() {
            translate([0, 24.29, 21.3]) {
              rotate([-90, 0, 0]) {
                cylinder(h = 1.18, r1 = 8.83, r2 = 7.65);
              }
            }
            translate([0, 24.29, 41.3]) {
              rotate([-90, 0, 0]) {
                cylinder(h = 1.18, r1 = 8.83, r2 = 7.65);
              }
            }
          }
        }
        translate([0, 46.3, 0]) {
          rotate([90, 0, 0]) {
            linear_extrude(height = 20) {
              polygon(points = [[7, 25.85], [10.15, 29], [7, 32.15], [-7, 32.15], [-10.15, 29], [-7, 25.85]]);
            }
          }
        }
      }
    }
    translate([0, 42.8, 21.3]) {
      cuboid([8, 37, 15]);
    }
  }
  translate([0, -5.2, 2.8]) {
    cuboid([11.4, 22, 2.1]);
  }
}
$fn = 50;