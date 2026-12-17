difference() {
  difference() {
    difference() {
      difference() {
        union() {
          cube([20, 30, 2.4]);
          cube([6, 30, 25]);
        }
        translate([0, 0, -1]) {
          linear_extrude(height = 24.35) {
            offset(r = 0.35) {
              polygon(points = [[-1, 11], [0, 11], [3, 9], [3, 21], [0, 19], [-1, 19]]);
            }
          }
        }
      }
      translate([18, 4, -1]) {
        cube([3, 1.5, 4]);
      }
    }
    translate([18, 8, -1]) {
      cube([3, 1.5, 4]);
    }
  }
  translate([18, 12, -1]) {
    cube([3, 1.5, 4]);
  }
}
$fn = 50;