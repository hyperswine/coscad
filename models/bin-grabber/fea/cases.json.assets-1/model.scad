union() {
  union() {
    union() {
      intersection() {
        union() {
          difference() {
            difference() {
              union() {
                union() {
                  union() {
                    union() {
                      hull() {
                        translate([56.97056272, 0, 0]) {
                          translate([0, 40, 0]) {
                            union() {
                              translate([0, 0, 2.5]) {
                                cylinder(h = 15, r = 12);
                              }
                              cylinder(h = 20, r = 9.5);
                            }
                          }
                        }
                        translate([56.97056272, 0, 0]) {
                          translate([0, -40, 0]) {
                            union() {
                              translate([0, 0, 2.5]) {
                                cylinder(h = 15, r = 12);
                              }
                              cylinder(h = 20, r = 9.5);
                            }
                          }
                        }
                      }
                      hull() {
                        translate([56.97056272, 0, 0]) {
                          union() {
                            translate([0, -18.5, 0]) {
                              cube([1, 37, 20]);
                            }
                            translate([0, -21, 0]) {
                              translate([0, 0, 2.5]) {
                                cube([1, 42, 15]);
                              }
                            }
                          }
                        }
                        translate([78.97056272, 0, 0]) {
                          union() {
                            translate([0, -8.5, 0]) {
                              cube([1, 17, 20]);
                            }
                            translate([0, -11, 0]) {
                              translate([0, 0, 2.5]) {
                                cube([1, 22, 15]);
                              }
                            }
                          }
                        }
                      }
                    }
                    hull() {
                      translate([78.97056272, 0, 0]) {
                        union() {
                          translate([0, -8.5, 0]) {
                            cube([1, 17, 20]);
                          }
                          translate([0, -11, 0]) {
                            translate([0, 0, 2.5]) {
                              cube([1, 22, 15]);
                            }
                          }
                        }
                      }
                      translate([130, 0, 0]) {
                        union() {
                          translate([0, -12.5, 0]) {
                            cube([1, 25, 20]);
                          }
                          translate([0, -15, 0]) {
                            translate([0, 0, 2.5]) {
                              cube([1, 30, 15]);
                            }
                          }
                        }
                      }
                    }
                  }
                  hull() {
                    translate([130, 0, 0]) {
                      union() {
                        translate([0, -12.5, 0]) {
                          cube([1, 25, 20]);
                        }
                        translate([0, -15, 0]) {
                          translate([0, 0, 2.5]) {
                            cube([1, 30, 15]);
                          }
                        }
                      }
                    }
                    translate([259, 0, 0]) {
                      union() {
                        translate([0, -12.5, 0]) {
                          cube([1, 25, 20]);
                        }
                        translate([0, -15, 0]) {
                          translate([0, 0, 2.5]) {
                            cube([1, 30, 15]);
                          }
                        }
                      }
                    }
                  }
                }
                hull() {
                  hull() {
                    translate([305.47012896, 0, 0]) {
                      union() {
                        translate([0, 0, 2.5]) {
                          cylinder(h = 15, r = 34);
                        }
                        cylinder(h = 20, r = 31.5);
                      }
                    }
                    translate([299.813274701, 0, 0]) {
                      translate([0, -5.656854259, 0]) {
                        union() {
                          translate([0, 0, 2.5]) {
                            cylinder(h = 15, r = 34);
                          }
                          cylinder(h = 20, r = 31.5);
                        }
                      }
                    }
                  }
                  translate([259, 0, 0]) {
                    union() {
                      translate([0, -12.5, 0]) {
                        cube([1, 25, 20]);
                      }
                      translate([0, -15, 0]) {
                        translate([0, 0, 2.5]) {
                          cube([1, 30, 15]);
                        }
                      }
                    }
                  }
                }
              }
              translate([353.55339, 0, 0]) {
                rotate([0, 0, 135]) {
                  translate([0, 0, -1]) {
                    union() {
                      translate([34, 0, 0]) {
                        translate([0, 42, 0]) {
                          cylinder(h = 22, r = 18);
                        }
                      }
                      translate([16, 0, 0]) {
                        translate([0, 42, 0]) {
                          cube([36, 90, 22]);
                        }
                      }
                    }
                  }
                }
              }
            }
            translate([353.55339, 0, 0]) {
              rotate([0, 0, 135]) {
                translate([0, 0, -1]) {
                  translate([-5, 0, 0]) {
                    translate([0, 62, 0]) {
                      cube([21, 40, 22]);
                    }
                  }
                }
              }
            }
          }
          translate([353.55339, 0, 0]) {
            rotate([0, 0, 135]) {
              hull() {
                translate([0, 42, 0]) {
                  cube([16, 20, 20]);
                }
                translate([8, 0, 0]) {
                  translate([0, 62, 0]) {
                    cylinder(h = 20, r = 8);
                  }
                }
              }
            }
          }
        }
        translate([150, 0, 0]) {
          translate([0, -80, 0]) {
            cube([220, 160, 20]);
          }
        }
      }
      intersection() {
        translate([299.813274701, 0, 0]) {
          translate([0, -5.656854259, 0]) {
            cylinder(h = 20, r = 18);
          }
        }
        translate([309.813274701, 0, 0]) {
          translate([0, -13.656854259, 0]) {
            cube([10, 16, 20]);
          }
        }
      }
    }
    intersection() {
      translate([299.813274701, 0, 0]) {
        translate([0, -5.656854259, 0]) {
          cylinder(h = 20, r = 18);
        }
      }
      translate([291.813274701, 0, 0]) {
        translate([0, 4.343145741, 0]) {
          cube([16, 10, 20]);
        }
      }
    }
  }
  translate([297.227488104, 0, 0]) {
    translate([0, -30.87005773, 0]) {
      cube([8, 8, 20]);
    }
  }
}
$fn = 50;