translate([12, 0, 0]) {
  mirror([1, 0, 0]) {
    difference() {
      difference() {
        union() {
          union() {
            cube([4, 200, 200]);
            union() {
              translate([4, 0, 28]) {
                cube([8, 200, 3]);
              }
              translate([4, 0, 76]) {
                cube([8, 200, 3]);
              }
              translate([4, 0, 124]) {
                cube([8, 200, 3]);
              }
            }
          }
          union() {
            union() {
              union() {
                translate([4, 0, 0]) {
                  cube([8, 30, 28]);
                }
                translate([4, 170, 0]) {
                  cube([8, 30, 28]);
                }
              }
              translate([4, 0, 172]) {
                cube([8, 30, 28]);
              }
            }
            translate([4, 170, 172]) {
              cube([8, 30, 28]);
            }
          }
        }
        union() {
          union() {
            union() {
              translate([-2, 3.7, 9.7]) {
                cube([16, 12.6, 15.6]);
              }
              translate([-2, 183.7, 9.7]) {
                cube([16, 12.6, 15.6]);
              }
            }
            translate([-2, 3.7, 174.7]) {
              cube([16, 12.6, 15.6]);
            }
          }
          translate([-2, 183.7, 174.7]) {
            cube([16, 12.6, 15.6]);
          }
        }
      }
      union() {
        translate([-1, 30, 40]) {
          cube([6, 140, 28]);
        }
        translate([-1, 30, 88]) {
          cube([6, 140, 28]);
        }
        translate([-1, 30, 136]) {
          cube([6, 140, 28]);
        }
      }
    }
  }
}
$fn = 50;