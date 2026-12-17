linear_extrude(height = 6) {
  offset(r = 0.1) {
    polygon(points = [[-12, -7], [0, -4], [12, -7], [12, 7], [0, 4], [-12, 7]]);
  }
}
$fn = 50;