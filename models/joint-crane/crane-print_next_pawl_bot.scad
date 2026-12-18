difference() {
  union() {
    union() {
      cylinder(h = 15.2, r = 6);
      linear_extrude(height = 4) {
        polygon(points = [[-8.09, -19.73], [-6.99, -17.3], [-0.3, -0.59], [-5.46, 1.48], [-10.1, -10.13], [-12.33, -17.28]]);
      }
    }
    linear_extrude(height = 4) {
      polygon(points = [[-8.99, -10.04], [-7.13, -5.39], [-24, -10], [-24, -14]]);
    }
  }
  translate([0, 0, -5]) {
    cylinder(h = 40, r = 4.2);
  }
}
$fn = 50;