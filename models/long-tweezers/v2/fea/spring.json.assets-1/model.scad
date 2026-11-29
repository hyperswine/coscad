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
                                union() {
                                  union() {
                                    union() {
                                      union() {
                                        union() {
                                          union() {
                                            linear_extrude(height = 3) {
                                              polygon(points = [[61, -11.326], [99, -11.326], [99, -9.326], [61, -9.326]]);
                                            }
                                            linear_extrude(height = 3) {
                                              polygon(points = [[61, -6.163], [99, -6.163], [99, -4.163], [61, -4.163]]);
                                            }
                                          }
                                          linear_extrude(height = 3) {
                                            polygon(points = [[61, -1], [99, -1], [99, 1], [61, 1]]);
                                          }
                                        }
                                        linear_extrude(height = 3) {
                                          polygon(points = [[61, 4.163], [99, 4.163], [99, 6.163], [61, 6.163]]);
                                        }
                                      }
                                      linear_extrude(height = 3) {
                                        polygon(points = [[61, 9.326], [99, 9.326], [99, 11.326], [61, 11.326]]);
                                      }
                                    }
                                    linear_extrude(height = 3) {
                                      polygon(points = [[100, -10.326], [100, -5.163], [98, -5.163], [98, -10.326]]);
                                    }
                                  }
                                  linear_extrude(height = 3) {
                                    polygon(points = [[62, -5.163], [62, 0], [60, 0], [60, -5.163]]);
                                  }
                                }
                                linear_extrude(height = 3) {
                                  polygon(points = [[100, 0], [100, 5.163], [98, 5.163], [98, 0]]);
                                }
                              }
                              linear_extrude(height = 3) {
                                polygon(points = [[62, 5.163], [62, 10.326], [60, 10.326], [60, 5.163]]);
                              }
                            }
                            linear_extrude(height = 3) {
                              polygon(points = [[62, -13.426], [62, -10.326], [60, -10.326], [60, -13.426]]);
                            }
                          }
                          linear_extrude(height = 3) {
                            polygon(points = [[100, 10.326], [100, 13.426], [98, 13.426], [98, 10.326]]);
                          }
                        }
                        translate([61, 0, 0]) {
                          translate([0, -10.326, 0]) {
                            cylinder(h = 3, r = 1);
                          }
                        }
                      }
                      translate([99, 0, 0]) {
                        translate([0, -10.326, 0]) {
                          cylinder(h = 3, r = 1);
                        }
                      }
                    }
                    translate([61, 0, 0]) {
                      translate([0, -5.163, 0]) {
                        cylinder(h = 3, r = 1);
                      }
                    }
                  }
                  translate([99, 0, 0]) {
                    translate([0, -5.163, 0]) {
                      cylinder(h = 3, r = 1);
                    }
                  }
                }
                translate([61, 0, 0]) {
                  translate([0, 0, 0]) {
                    cylinder(h = 3, r = 1);
                  }
                }
              }
              translate([99, 0, 0]) {
                translate([0, 0, 0]) {
                  cylinder(h = 3, r = 1);
                }
              }
            }
            translate([61, 0, 0]) {
              translate([0, 5.163, 0]) {
                cylinder(h = 3, r = 1);
              }
            }
          }
          translate([99, 0, 0]) {
            translate([0, 5.163, 0]) {
              cylinder(h = 3, r = 1);
            }
          }
        }
        translate([61, 0, 0]) {
          translate([0, 10.326, 0]) {
            cylinder(h = 3, r = 1);
          }
        }
      }
      translate([99, 0, 0]) {
        translate([0, 10.326, 0]) {
          cylinder(h = 3, r = 1);
        }
      }
    }
    linear_extrude(height = 3) {
      polygon(points = [[59.5, 13.126], [100.5, 13.126], [100.5, 16.126], [59.5, 16.126]]);
    }
  }
  linear_extrude(height = 3) {
    polygon(points = [[59.5, -16.126], [100.5, -16.126], [100.5, -13.126], [59.5, -13.126]]);
  }
}
$fn = 50;