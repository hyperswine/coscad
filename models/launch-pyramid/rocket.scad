union() {
  union() {
    translate([-22, -17, 0]) {
      cube([70, 34, 1.2]);
    }
    translate([0, 0, 1.2]) {
      union() {
        union() {
          cylinder(h = 10, r1 = 7, r2 = 4);
          translate([0, 0, 10]) {
            cylinder(h = 6, r1 = 4, r2 = 10);
          }
        }
        rotate_extrude(angle = 360) {
          polygon(points = [[0, 16], [10, 16], [10, 110], [9.9, 118], [9.4, 126], [8.5, 133], [7.2, 139], [5.6, 144], [3.6, 148], [1.8, 149.6], [0, 150]]);
        }
      }
    }
  }
  translate([30, 0, 1.2]) {
    union() {
      union() {
        translate([-4.5, -2.5, 0]) {
          cube([9, 5, 42]);
        }
        translate([-6.5, -3, 42]) {
          cube([13, 6, 32]);
        }
      }
      translate([0, 0, 80.8]) {
        sphere(6.2);
      }
    }
  }
}
$fn = 50;