difference() {
  difference() {
    union() {
      union() {
        rotate([0, 0, 22.5]) {
          cylinder(h = 8, r = 59.53, $fn = 8);
        }
        translate([0, 0, 8]) {
          cylinder(h = 34, r = 10);
        }
      }
      translate([0, 0, 42]) {
        cylinder(h = 7.6, r1 = 10, r2 = 2.4);
      }
    }
    translate([55, 12, 0]) {
      translate([0, 0, 2]) {
        linear_extrude(height = 10) {
          offset(r = 0.15) {
            polygon(points = [[-12, -7], [0, -4], [12, -7], [12, 7], [0, 4], [-12, 7]]);
          }
        }
      }
    }
  }
  translate([55, -12, 0]) {
    translate([0, 0, 2]) {
      linear_extrude(height = 10) {
        offset(r = 0.15) {
          polygon(points = [[-12, -7], [0, -4], [12, -7], [12, 7], [0, 4], [-12, 7]]);
        }
      }
    }
  }
}
$fn = 50;