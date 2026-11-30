include <BOSL2/std.scad>

translate([0, 0, 60]) {
  union() {
    difference() {
      prismoid(size1 = [190, 90], size2 = [244, 134], h = 120, anchor = CENTER);
      translate([0, 0, 1.2]) {
        prismoid(size1 = [188.5, 88.5], size2 = [242.5, 132.5], h = 120, anchor = CENTER);
      }
    }
    difference() {
      intersection() {
        prismoid(size1 = [190, 90], size2 = [244, 134], h = 120, anchor = CENTER);
        translate([0, 0, 56]) {
          cuboid([246, 136, 8]);
        }
      }
      translate([0, 0, 1.2]) {
        prismoid(size1 = [186.54, 86.54], size2 = [240.54, 130.54], h = 120, anchor = CENTER);
      }
    }
  }
}
$fn = 50;