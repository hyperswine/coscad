include <BOSL2/std.scad>

union() {
  union() {
    translate([5.95, 1.0625, 0.425]) {
      cuboid([11.9, 2.125, 0.85]);
    }
    union() {
      union() {
        union() {
          union() {
            union() {
              translate([1, 0, 0]) {
                translate([0, 1.0625, 0]) {
                  hull() {
                    translate([0, 0, 1.055]) {
                      ycyl(r = 0.555, l = 2.125);
                    }
                    translate([0, 0, 0.75]) {
                      cuboid([1.3, 2.125, 0.4]);
                    }
                  }
                }
              }
              translate([3, 0, 0]) {
                translate([0, 1.0625, 0]) {
                  hull() {
                    translate([0, 0, 1.055]) {
                      ycyl(r = 0.555, l = 2.125);
                    }
                    translate([0, 0, 0.75]) {
                      cuboid([1.3, 2.125, 0.4]);
                    }
                  }
                }
              }
            }
            translate([5, 0, 0]) {
              translate([0, 1.0625, 0]) {
                hull() {
                  translate([0, 0, 1.055]) {
                    ycyl(r = 0.555, l = 2.125);
                  }
                  translate([0, 0, 0.75]) {
                    cuboid([1.3, 2.125, 0.4]);
                  }
                }
              }
            }
          }
          translate([7, 0, 0]) {
            translate([0, 1.0625, 0]) {
              hull() {
                translate([0, 0, 1.055]) {
                  ycyl(r = 0.555, l = 2.125);
                }
                translate([0, 0, 0.75]) {
                  cuboid([1.3, 2.125, 0.4]);
                }
              }
            }
          }
        }
        translate([9, 0, 0]) {
          translate([0, 1.0625, 0]) {
            hull() {
              translate([0, 0, 1.055]) {
                ycyl(r = 0.555, l = 2.125);
              }
              translate([0, 0, 0.75]) {
                cuboid([1.3, 2.125, 0.4]);
              }
            }
          }
        }
      }
      translate([11, 0, 0]) {
        translate([0, 1.0625, 0]) {
          hull() {
            translate([0, 0, 1.055]) {
              ycyl(r = 0.555, l = 2.125);
            }
            translate([0, 0, 0.75]) {
              cuboid([1.3, 2.125, 0.4]);
            }
          }
        }
      }
    }
  }
  translate([0, 2.125, 0]) {
    rotate([180, 0, 0]) {
      union() {
        translate([5.95, 1.0625, 0.425]) {
          cuboid([11.9, 2.125, 0.85]);
        }
        union() {
          union() {
            union() {
              union() {
                union() {
                  translate([1, 0, 0]) {
                    translate([0, 1.0625, 0]) {
                      hull() {
                        translate([0, 0, 1.055]) {
                          ycyl(r = 0.555, l = 2.125);
                        }
                        translate([0, 0, 0.75]) {
                          cuboid([1.3, 2.125, 0.4]);
                        }
                      }
                    }
                  }
                  translate([3, 0, 0]) {
                    translate([0, 1.0625, 0]) {
                      hull() {
                        translate([0, 0, 1.055]) {
                          ycyl(r = 0.555, l = 2.125);
                        }
                        translate([0, 0, 0.75]) {
                          cuboid([1.3, 2.125, 0.4]);
                        }
                      }
                    }
                  }
                }
                translate([5, 0, 0]) {
                  translate([0, 1.0625, 0]) {
                    hull() {
                      translate([0, 0, 1.055]) {
                        ycyl(r = 0.555, l = 2.125);
                      }
                      translate([0, 0, 0.75]) {
                        cuboid([1.3, 2.125, 0.4]);
                      }
                    }
                  }
                }
              }
              translate([7, 0, 0]) {
                translate([0, 1.0625, 0]) {
                  hull() {
                    translate([0, 0, 1.055]) {
                      ycyl(r = 0.555, l = 2.125);
                    }
                    translate([0, 0, 0.75]) {
                      cuboid([1.3, 2.125, 0.4]);
                    }
                  }
                }
              }
            }
            translate([9, 0, 0]) {
              translate([0, 1.0625, 0]) {
                hull() {
                  translate([0, 0, 1.055]) {
                    ycyl(r = 0.555, l = 2.125);
                  }
                  translate([0, 0, 0.75]) {
                    cuboid([1.3, 2.125, 0.4]);
                  }
                }
              }
            }
          }
          translate([11, 0, 0]) {
            translate([0, 1.0625, 0]) {
              hull() {
                translate([0, 0, 1.055]) {
                  ycyl(r = 0.555, l = 2.125);
                }
                translate([0, 0, 0.75]) {
                  cuboid([1.3, 2.125, 0.4]);
                }
              }
            }
          }
        }
      }
    }
  }
}
$fn = 50;