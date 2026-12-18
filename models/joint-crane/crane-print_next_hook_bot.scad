difference() {
  difference() {
    difference() {
      union() {
        union() {
          union() {
            translate([-6, -3, 0]) {
              cube([12, 28, 6]);
            }
            translate([-10, -4, 0]) {
              cube([20, 4, 6]);
            }
          }
          translate([-5, -14, 0]) {
            cube([10, 12, 6]);
          }
        }
        translate([0, -23, 0]) {
          cylinder(h = 6, r = 12.5);
        }
      }
      translate([0, -23, -5]) {
        cylinder(h = 20, r = 6.5);
      }
    }
    translate([3, -23, -5]) {
      cube([20, 9, 20]);
    }
  }
  translate([-2.7, 15.5, -5]) {
    cube([5.4, 6, 20]);
  }
}
$fn = 50;