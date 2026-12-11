include <BOSL2/std.scad>

translate([12, 0, 0]) {
  mirror([1, 0, 0]) {
    difference() {
      difference() {
        union() {
          cube([4, 200, 164]);
          union() {
            translate([4, 0, 10]) {
              cube([8, 200, 3]);
            }
            translate([4, 0, 58]) {
              cube([8, 200, 3]);
            }
            translate([4, 0, 106]) {
              cube([8, 200, 3]);
            }
          }
        }
        union() {
          union() {
            union() {
              translate([2, 7.5, 5]) {
                xcyl(r = 1.7, l = 6);
              }
              translate([2, 192.5, 5]) {
                xcyl(r = 1.7, l = 6);
              }
            }
            translate([2, 7.5, 159]) {
              xcyl(r = 1.7, l = 6);
            }
          }
          translate([2, 192.5, 159]) {
            xcyl(r = 1.7, l = 6);
          }
        }
      }
      union() {
        translate([-1, 30, 22]) {
          cube([6, 140, 28]);
        }
        translate([-1, 30, 70]) {
          cube([6, 140, 28]);
        }
        translate([-1, 30, 118]) {
          cube([6, 140, 28]);
        }
      }
    }
  }
}
$fn = 50;