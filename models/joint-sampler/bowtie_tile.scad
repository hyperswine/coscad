difference() {
  translate([0, -15, 0]) {
    cube([40, 30, 6]);
  }
  translate([0, 0, -2]) {
    linear_extrude(height = 10) {
      offset(r = 0.15) {
        polygon(points = [[-12, -7], [0, -4], [12, -7], [12, 7], [0, 4], [-12, 7]]);
      }
    }
  }
}
$fn = 50;