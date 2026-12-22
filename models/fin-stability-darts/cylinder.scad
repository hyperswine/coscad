difference() {
  rotate_extrude(angle = 360) {
    polygon(points = [[0, 0], [12, 0], [12, 160], [0, 160]]);
  }
  rotate_extrude(angle = 360) {
    polygon(points = [[0, 2], [10, 2], [10, 140], [0, 150]]);
  }
}
$fn = 50;