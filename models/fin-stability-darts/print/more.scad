union() {
  union() {
    union() {
      union() {
        translate([-96, 0, 0]) {
          union() {
            difference() {
              rotate_extrude(angle = 360) {
                polygon(points = [[0, 0], [12, 0], [12, 120], [11.89, 124], [11.56, 128], [11, 132], [10.22, 136], [9.19, 140], [7.92, 144], [6.39, 148], [4.57, 152], [3.9, 154], [2.8, 155.8], [1.5, 156.8], [0, 157]]);
              }
              rotate_extrude(angle = 360) {
                polygon(points = [[0, 2], [10, 2], [10, 100], [0, 110]]);
              }
            }
            cylinder(h = 0.2, r = 16);
          }
        }
        translate([20, 0, 0]) {
          rotate([0, 0, 45]) {
            difference() {
              union() {
                rotate_extrude(angle = 360) {
                  polygon(points = [[0, 0], [12, 0], [12, 120], [11.89, 124], [11.56, 128], [11, 132], [10.22, 136], [9.19, 140], [7.92, 144], [6.39, 148], [4.57, 152], [3.9, 154], [2.8, 155.8], [1.5, 156.8], [0, 157]]);
                }
                union() {
                  union() {
                    union() {
                      rotate([90, 0, 0]) {
                        hull() {
                          translate([0, 0, -0.8]) {
                            linear_extrude(height = 1.6) {
                              polygon(points = [[11, 0], [40, 0], [40, 22], [11, 50]]);
                            }
                          }
                          translate([0, 0, -2]) {
                            linear_extrude(height = 4) {
                              polygon(points = [[11, 0], [12.5, 0], [12.5, 48.5], [11, 50]]);
                            }
                          }
                        }
                      }
                      rotate([0, 0, 90]) {
                        rotate([90, 0, 0]) {
                          hull() {
                            translate([0, 0, -0.8]) {
                              linear_extrude(height = 1.6) {
                                polygon(points = [[11, 0], [40, 0], [40, 22], [11, 50]]);
                              }
                            }
                            translate([0, 0, -2]) {
                              linear_extrude(height = 4) {
                                polygon(points = [[11, 0], [12.5, 0], [12.5, 48.5], [11, 50]]);
                              }
                            }
                          }
                        }
                      }
                    }
                    rotate([0, 0, 180]) {
                      rotate([90, 0, 0]) {
                        hull() {
                          translate([0, 0, -0.8]) {
                            linear_extrude(height = 1.6) {
                              polygon(points = [[11, 0], [40, 0], [40, 22], [11, 50]]);
                            }
                          }
                          translate([0, 0, -2]) {
                            linear_extrude(height = 4) {
                              polygon(points = [[11, 0], [12.5, 0], [12.5, 48.5], [11, 50]]);
                            }
                          }
                        }
                      }
                    }
                  }
                  rotate([0, 0, 270]) {
                    rotate([90, 0, 0]) {
                      hull() {
                        translate([0, 0, -0.8]) {
                          linear_extrude(height = 1.6) {
                            polygon(points = [[11, 0], [40, 0], [40, 22], [11, 50]]);
                          }
                        }
                        translate([0, 0, -2]) {
                          linear_extrude(height = 4) {
                            polygon(points = [[11, 0], [12.5, 0], [12.5, 48.5], [11, 50]]);
                          }
                        }
                      }
                    }
                  }
                }
              }
              rotate_extrude(angle = 360) {
                polygon(points = [[0, 2], [10, 2], [10, 100], [0, 110]]);
              }
            }
          }
        }
      }
      translate([-64, 0, 0]) {
        union() {
          difference() {
            rotate_extrude(angle = 360) {
              polygon(points = [[0, 0], [8, 0], [12, 20], [12, 160], [0, 160]]);
            }
            rotate_extrude(angle = 360) {
              polygon(points = [[0, 2], [6, 2], [10, 20], [10, 140], [0, 150]]);
            }
          }
          cylinder(h = 0.2, r = 16);
        }
      }
    }
    translate([82, 0, 0]) {
      rotate([0, 0, 45]) {
        difference() {
          union() {
            rotate_extrude(angle = 360) {
              polygon(points = [[0, 0], [8, 0], [12, 20], [12, 160], [0, 160]]);
            }
            union() {
              union() {
                union() {
                  rotate([90, 0, 0]) {
                    hull() {
                      translate([0, 0, -0.8]) {
                        linear_extrude(height = 1.6) {
                          polygon(points = [[7, 0], [40, 0], [40, 22], [11, 50], [11, 20]]);
                        }
                      }
                      translate([0, 0, -2]) {
                        linear_extrude(height = 4) {
                          polygon(points = [[7, 0], [12.5, 0], [12.5, 48.5], [11, 50], [11, 20]]);
                        }
                      }
                    }
                  }
                  rotate([0, 0, 90]) {
                    rotate([90, 0, 0]) {
                      hull() {
                        translate([0, 0, -0.8]) {
                          linear_extrude(height = 1.6) {
                            polygon(points = [[7, 0], [40, 0], [40, 22], [11, 50], [11, 20]]);
                          }
                        }
                        translate([0, 0, -2]) {
                          linear_extrude(height = 4) {
                            polygon(points = [[7, 0], [12.5, 0], [12.5, 48.5], [11, 50], [11, 20]]);
                          }
                        }
                      }
                    }
                  }
                }
                rotate([0, 0, 180]) {
                  rotate([90, 0, 0]) {
                    hull() {
                      translate([0, 0, -0.8]) {
                        linear_extrude(height = 1.6) {
                          polygon(points = [[7, 0], [40, 0], [40, 22], [11, 50], [11, 20]]);
                        }
                      }
                      translate([0, 0, -2]) {
                        linear_extrude(height = 4) {
                          polygon(points = [[7, 0], [12.5, 0], [12.5, 48.5], [11, 50], [11, 20]]);
                        }
                      }
                    }
                  }
                }
              }
              rotate([0, 0, 270]) {
                rotate([90, 0, 0]) {
                  hull() {
                    translate([0, 0, -0.8]) {
                      linear_extrude(height = 1.6) {
                        polygon(points = [[7, 0], [40, 0], [40, 22], [11, 50], [11, 20]]);
                      }
                    }
                    translate([0, 0, -2]) {
                      linear_extrude(height = 4) {
                        polygon(points = [[7, 0], [12.5, 0], [12.5, 48.5], [11, 50], [11, 20]]);
                      }
                    }
                  }
                }
              }
            }
          }
          rotate_extrude(angle = 360) {
            polygon(points = [[0, 2], [6, 2], [10, 20], [10, 140], [0, 150]]);
          }
        }
      }
    }
  }
  translate([-32, 0, 0]) {
    union() {
      difference() {
        rotate_extrude(angle = 360) {
          polygon(points = [[0, 0], [12, 0], [12, 160], [0, 160]]);
        }
        rotate_extrude(angle = 360) {
          polygon(points = [[0, 2], [10, 2], [10, 140], [0, 150]]);
        }
      }
      cylinder(h = 0.2, r = 16);
    }
  }
}
$fn = 50;