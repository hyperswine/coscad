difference() {
  union() {
    union() {
      difference() {
        union() {
          cube([40, 40, 2]);
          difference() {
            translate([3.3, 3.3, 2]) {
              cube([33.4, 33.4, 10]);
            }
            translate([4.9, 4.9, 1]) {
              cube([30.2, 30.2, 12]);
            }
          }
        }
        union() {
          union() {
            union() {
              translate([1.5, 13, 2.5]) {
                cube([4, 1, 11]);
              }
              translate([1.5, 26, 2.5]) {
                cube([4, 1, 11]);
              }
            }
            translate([34.5, 13, 2.5]) {
              cube([4, 1, 11]);
            }
          }
          translate([34.5, 26, 2.5]) {
            cube([4, 1, 11]);
          }
        }
      }
      translate([0, 25, 0]) {
        rotate([90, 0, 0]) {
          linear_extrude(height = 10) {
            polygon(points = [[3.4, 9.6], [2.4, 10.5], [3.4, 11.4]]);
          }
        }
      }
    }
    translate([0, 25, 0]) {
      rotate([90, 0, 0]) {
        linear_extrude(height = 10) {
          polygon(points = [[36.6, 9.6], [37.6, 10.5], [36.6, 11.4]]);
        }
      }
    }
  }
  translate([18, -0.5, -1]) {
    cube([3, 1.5, 3]);
  }
}
$fn = 50;