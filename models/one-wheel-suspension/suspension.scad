include <BOSL2/std.scad>

union() {
  union() {
    union() {
      union() {
        union() {
          union() {
            union() {
              union() {
                difference() {
                  difference() {
                    union() {
                      union() {
                        union() {
                          translate([-8, 9, -8]) {
                            cube([16, 5, 34]);
                          }
                          translate([-8, -14, -8]) {
                            cube([16, 5, 34]);
                          }
                        }
                        translate([-8, -14, 26]) {
                          cube([16, 28, 6]);
                        }
                      }
                      translate([-8, -6, 32]) {
                        cube([16, 12, 70]);
                      }
                    }
                    ycyl(r = 4.05, l = 40);
                  }
                  translate([0, 0, 96.2]) {
                    ycyl(r = 2.1, l = 20);
                  }
                }
                rotate([90, 0, 0]) {
                  translate([0, 0, -8.5]) {
                    difference() {
                      rotate_extrude(angle = 360) {
                        polygon(points = [[16, 0], [21, 0], [22, 1], [22, 16], [21, 17], [16, 17], [16, 15.5], [18, 13.5], [18, 3.5], [16, 1.5]]);
                      }
                      union() {
                        rotate([0, 0, 0]) {
                          translate([23, 0, 8.5]) {
                            cuboid([4, 2.4, 19]);
                          }
                        }
                        rotate([0, 0, 22.5]) {
                          translate([23, 0, 8.5]) {
                            cuboid([4, 2.4, 19]);
                          }
                        }
                        rotate([0, 0, 45]) {
                          translate([23, 0, 8.5]) {
                            cuboid([4, 2.4, 19]);
                          }
                        }
                        rotate([0, 0, 67.5]) {
                          translate([23, 0, 8.5]) {
                            cuboid([4, 2.4, 19]);
                          }
                        }
                        rotate([0, 0, 90]) {
                          translate([23, 0, 8.5]) {
                            cuboid([4, 2.4, 19]);
                          }
                        }
                        rotate([0, 0, 112.5]) {
                          translate([23, 0, 8.5]) {
                            cuboid([4, 2.4, 19]);
                          }
                        }
                        rotate([0, 0, 135]) {
                          translate([23, 0, 8.5]) {
                            cuboid([4, 2.4, 19]);
                          }
                        }
                        rotate([0, 0, 157.5]) {
                          translate([23, 0, 8.5]) {
                            cuboid([4, 2.4, 19]);
                          }
                        }
                        rotate([0, 0, 180]) {
                          translate([23, 0, 8.5]) {
                            cuboid([4, 2.4, 19]);
                          }
                        }
                        rotate([0, 0, 202.5]) {
                          translate([23, 0, 8.5]) {
                            cuboid([4, 2.4, 19]);
                          }
                        }
                        rotate([0, 0, 225]) {
                          translate([23, 0, 8.5]) {
                            cuboid([4, 2.4, 19]);
                          }
                        }
                        rotate([0, 0, 247.5]) {
                          translate([23, 0, 8.5]) {
                            cuboid([4, 2.4, 19]);
                          }
                        }
                        rotate([0, 0, 270]) {
                          translate([23, 0, 8.5]) {
                            cuboid([4, 2.4, 19]);
                          }
                        }
                        rotate([0, 0, 292.5]) {
                          translate([23, 0, 8.5]) {
                            cuboid([4, 2.4, 19]);
                          }
                        }
                        rotate([0, 0, 315]) {
                          translate([23, 0, 8.5]) {
                            cuboid([4, 2.4, 19]);
                          }
                        }
                        rotate([0, 0, 337.5]) {
                          translate([23, 0, 8.5]) {
                            cuboid([4, 2.4, 19]);
                          }
                        }
                      }
                    }
                  }
                }
              }
              rotate([90, 0, 0]) {
                translate([0, 0, -7]) {
                  difference() {
                    union() {
                      union() {
                        union() {
                          cylinder(h = 2, r1 = 16.5, r2 = 18.5);
                          translate([0, 0, 2]) {
                            cylinder(h = 10, r = 18.5);
                          }
                        }
                        translate([0, 0, 12]) {
                          cylinder(h = 2, r1 = 18.5, r2 = 16.5);
                        }
                      }
                      cylinder(h = 15.8, r = 7);
                    }
                    translate([0, 0, -5]) {
                      cylinder(h = 30, r = 4.15);
                    }
                  }
                }
              }
            }
            rotate([90, 0, 0]) {
              translate([0, 0, -8.8]) {
                translate([0, 0, 0.9]) {
                  tube(h = 1.8, or = 7, ir = 4.15);
                }
              }
            }
          }
          difference() {
            ycyl(r = 4, l = 28);
            translate([0, 0, -4.4]) {
              cuboid([10, 40, 2]);
            }
          }
        }
        translate([0, 0, 32]) {
          difference() {
            translate([0, 0, 1.5]) {
              cuboid([34, 34, 3]);
            }
            cuboid([16.6, 12.6, 10]);
          }
        }
      }
      translate([0, 0, 35]) {
        scale([1, 1, 0.9667]) {
          union() {
            union() {
              translate([0, 0, 1.5]) {
                tube(h = 3, or = 14, ir = 10.5);
              }
              translate([0, 0, 27]) {
                translate([0, 0, 1.5]) {
                  tube(h = 3, or = 14, ir = 10.5);
                }
              }
            }
            union() {
              rotate([0, 0, 0]) {
                intersection() {
                  translate([-3, 0, 15]) {
                    rotate([90, 0, 0]) {
                      tube(h = 5, or = 22, ir = 20.4);
                    }
                  }
                  translate([11, -5, 0]) {
                    cube([12, 10, 30]);
                  }
                }
              }
              rotate([0, 0, 45]) {
                intersection() {
                  translate([-3, 0, 15]) {
                    rotate([90, 0, 0]) {
                      tube(h = 5, or = 22, ir = 20.4);
                    }
                  }
                  translate([11, -5, 0]) {
                    cube([12, 10, 30]);
                  }
                }
              }
              rotate([0, 0, 90]) {
                intersection() {
                  translate([-3, 0, 15]) {
                    rotate([90, 0, 0]) {
                      tube(h = 5, or = 22, ir = 20.4);
                    }
                  }
                  translate([11, -5, 0]) {
                    cube([12, 10, 30]);
                  }
                }
              }
              rotate([0, 0, 135]) {
                intersection() {
                  translate([-3, 0, 15]) {
                    rotate([90, 0, 0]) {
                      tube(h = 5, or = 22, ir = 20.4);
                    }
                  }
                  translate([11, -5, 0]) {
                    cube([12, 10, 30]);
                  }
                }
              }
              rotate([0, 0, 180]) {
                intersection() {
                  translate([-3, 0, 15]) {
                    rotate([90, 0, 0]) {
                      tube(h = 5, or = 22, ir = 20.4);
                    }
                  }
                  translate([11, -5, 0]) {
                    cube([12, 10, 30]);
                  }
                }
              }
              rotate([0, 0, 225]) {
                intersection() {
                  translate([-3, 0, 15]) {
                    rotate([90, 0, 0]) {
                      tube(h = 5, or = 22, ir = 20.4);
                    }
                  }
                  translate([11, -5, 0]) {
                    cube([12, 10, 30]);
                  }
                }
              }
              rotate([0, 0, 270]) {
                intersection() {
                  translate([-3, 0, 15]) {
                    rotate([90, 0, 0]) {
                      tube(h = 5, or = 22, ir = 20.4);
                    }
                  }
                  translate([11, -5, 0]) {
                    cube([12, 10, 30]);
                  }
                }
              }
              rotate([0, 0, 315]) {
                intersection() {
                  translate([-3, 0, 15]) {
                    rotate([90, 0, 0]) {
                      tube(h = 5, or = 22, ir = 20.4);
                    }
                  }
                  translate([11, -5, 0]) {
                    cube([12, 10, 30]);
                  }
                }
              }
            }
          }
        }
      }
    }
    translate([0, 0, 64]) {
      difference() {
        union() {
          translate([-15, -15, 0]) {
            cube([30, 30, 30]);
          }
          hull() {
            translate([-15, -50, 24]) {
              cube([30, 100, 6]);
            }
            translate([-15, -15, 8]) {
              cube([30, 30, 1.0e-2]);
            }
          }
        }
        cuboid([16.6, 12.6, 80]);
      }
    }
  }
  translate([0, 0, 96.2]) {
    difference() {
      ycyl(r = 2, l = 40);
      translate([0, 0, -2.5]) {
        cuboid([6, 50, 2]);
      }
    }
  }
}
$fn = 50;