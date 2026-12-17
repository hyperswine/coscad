translate([0, 200, 12]) {
  rotate([180, 0, 0]) {
    mirror([1, 0, 0]) {
      translate([-220, 0, 0]) {
        union() {
          union() {
            union() {
              union() {
                difference() {
                  difference() {
                    difference() {
                      difference() {
                        difference() {
                          union() {
                            translate([0, 0, 10]) {
                              cube([220, 200, 2]);
                            }
                            difference() {
                              translate([3.3, 3.3, 0]) {
                                cube([210.4, 193.4, 10]);
                              }
                              translate([4.9, 4.9, -1]) {
                                cube([207.2, 190.2, 12]);
                              }
                            }
                          }
                          union() {
                            union() {
                              translate([41, 192.7, -1]) {
                                cube([38, 6, 11]);
                              }
                              translate([149, 192.7, -1]) {
                                cube([32, 6, 11]);
                              }
                            }
                            translate([209.7, 79, -1]) {
                              cube([6, 42, 11]);
                            }
                          }
                        }
                        union() {
                          translate([1.3, 43, -1]) {
                            cube([4, 1, 10.5]);
                          }
                          translate([1.3, 56, -1]) {
                            cube([4, 1, 10.5]);
                          }
                        }
                      }
                      union() {
                        translate([1.3, 143, -1]) {
                          cube([4, 1, 10.5]);
                        }
                        translate([1.3, 156, -1]) {
                          cube([4, 1, 10.5]);
                        }
                      }
                    }
                    union() {
                      translate([211.7, 35, -1]) {
                        cube([4, 1, 10.5]);
                      }
                      translate([211.7, 48, -1]) {
                        cube([4, 1, 10.5]);
                      }
                    }
                  }
                  union() {
                    translate([103, 194.7, -1]) {
                      cube([1, 4, 10.5]);
                    }
                    translate([116, 194.7, -1]) {
                      cube([1, 4, 10.5]);
                    }
                  }
                }
                translate([0, 55, 0]) {
                  rotate([90, 0, 0]) {
                    linear_extrude(height = 10) {
                      polygon(points = [[3.4, 0.6], [2.6, 1.5], [3.4, 2.4]]);
                    }
                  }
                }
              }
              translate([0, 155, 0]) {
                rotate([90, 0, 0]) {
                  linear_extrude(height = 10) {
                    polygon(points = [[3.4, 0.6], [2.6, 1.5], [3.4, 2.4]]);
                  }
                }
              }
            }
            translate([0, 47, 0]) {
              rotate([90, 0, 0]) {
                linear_extrude(height = 10) {
                  polygon(points = [[213.6, 0.6], [214.4, 1.5], [213.6, 2.4]]);
                }
              }
            }
          }
          translate([105, 0, 0]) {
            rotate([0, 0, 90]) {
              rotate([90, 0, 0]) {
                linear_extrude(height = 10) {
                  polygon(points = [[196.6, 0.6], [197.4, 1.5], [196.6, 2.4]]);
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