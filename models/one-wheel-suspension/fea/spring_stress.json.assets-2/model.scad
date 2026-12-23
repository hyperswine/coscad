include <BOSL2/std.scad>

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
$fn = 50;