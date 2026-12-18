include <BOSL2/std.scad>

union() {
  union() {
    union() {
      cylinder(h = 6, r = 7.51, $fn = 6);
      translate([0, 0, 6]) {
        cylinder(h = 20, r = 4);
      }
    }
    translate([0, 0, 26]) {
      cylinder(h = 1.5, r1 = 4, r2 = 3.05);
    }
  }
  translate([0, 0, 41.5]) {
    union() {
      translate([0, 0, -7.75]) {
        cyl(r = 3.05, h = 15.5, chamfer = 0.4);
      }
      intersection() {
        union() {
          translate([0, 0, -18]) {
            rotate([0, 0, -2160]) {
              hull() {
                hull() {
                  translate([3.02, 0, 0]) {
                    cuboid([4.0e-2, 4.0e-2, 2.2]);
                  }
                  translate([4, 0, 0]) {
                    cuboid([4.0e-2, 4.0e-2, 0.2]);
                  }
                }
                translate([0, 0, 0.125]) {
                  rotate([0, 0, 15]) {
                    hull() {
                      translate([3.02, 0, 0]) {
                        cuboid([4.0e-2, 4.0e-2, 2.2]);
                      }
                      translate([4, 0, 0]) {
                        cuboid([4.0e-2, 4.0e-2, 0.2]);
                      }
                    }
                  }
                }
              }
            }
          }
          translate([0, 0, -17.875]) {
            rotate([0, 0, -2145]) {
              hull() {
                hull() {
                  translate([3.02, 0, 0]) {
                    cuboid([4.0e-2, 4.0e-2, 2.2]);
                  }
                  translate([4, 0, 0]) {
                    cuboid([4.0e-2, 4.0e-2, 0.2]);
                  }
                }
                translate([0, 0, 0.125]) {
                  rotate([0, 0, 15]) {
                    hull() {
                      translate([3.02, 0, 0]) {
                        cuboid([4.0e-2, 4.0e-2, 2.2]);
                      }
                      translate([4, 0, 0]) {
                        cuboid([4.0e-2, 4.0e-2, 0.2]);
                      }
                    }
                  }
                }
              }
            }
          }
          translate([0, 0, -17.75]) {
            rotate([0, 0, -2130]) {
              hull() {
                hull() {
                  translate([3.02, 0, 0]) {
                    cuboid([4.0e-2, 4.0e-2, 2.2]);
                  }
                  translate([4, 0, 0]) {
                    cuboid([4.0e-2, 4.0e-2, 0.2]);
                  }
                }
                translate([0, 0, 0.125]) {
                  rotate([0, 0, 15]) {
                    hull() {
                      translate([3.02, 0, 0]) {
                        cuboid([4.0e-2, 4.0e-2, 2.2]);
                      }
                      translate([4, 0, 0]) {
                        cuboid([4.0e-2, 4.0e-2, 0.2]);
                      }
                    }
                  }
                }
              }
            }
          }
          translate([0, 0, -17.625]) {
            rotate([0, 0, -2115]) {
              hull() {
                hull() {
                  translate([3.02, 0, 0]) {
                    cuboid([4.0e-2, 4.0e-2, 2.2]);
                  }
                  translate([4, 0, 0]) {
                    cuboid([4.0e-2, 4.0e-2, 0.2]);
                  }
                }
                translate([0, 0, 0.125]) {
                  rotate([0, 0, 15]) {
                    hull() {
                      translate([3.02, 0, 0]) {
                        cuboid([4.0e-2, 4.0e-2, 2.2]);
                      }
                      translate([4, 0, 0]) {
                        cuboid([4.0e-2, 4.0e-2, 0.2]);
                      }
                    }
                  }
                }
              }
            }
          }
          translate([0, 0, -17.5]) {
            rotate([0, 0, -2100]) {
              hull() {
                hull() {
                  translate([3.02, 0, 0]) {
                    cuboid([4.0e-2, 4.0e-2, 2.2]);
                  }
                  translate([4, 0, 0]) {
                    cuboid([4.0e-2, 4.0e-2, 0.2]);
                  }
                }
                translate([0, 0, 0.125]) {
                  rotate([0, 0, 15]) {
                    hull() {
                      translate([3.02, 0, 0]) {
                        cuboid([4.0e-2, 4.0e-2, 2.2]);
                      }
                      translate([4, 0, 0]) {
                        cuboid([4.0e-2, 4.0e-2, 0.2]);
                      }
                    }
                  }
                }
              }
            }
          }
          translate([0, 0, -17.375]) {
            rotate([0, 0, -2085]) {
              hull() {
                hull() {
                  translate([3.02, 0, 0]) {
                    cuboid([4.0e-2, 4.0e-2, 2.2]);
                  }
                  translate([4, 0, 0]) {
                    cuboid([4.0e-2, 4.0e-2, 0.2]);
                  }
                }
                translate([0, 0, 0.125]) {
                  rotate([0, 0, 15]) {
                    hull() {
                      translate([3.02, 0, 0]) {
                        cuboid([4.0e-2, 4.0e-2, 2.2]);
                      }
                      translate([4, 0, 0]) {
                        cuboid([4.0e-2, 4.0e-2, 0.2]);
                      }
                    }
                  }
                }
              }
            }
          }
          translate([0, 0, -17.25]) {
            rotate([0, 0, -2070]) {
              hull() {
                hull() {
                  translate([3.02, 0, 0]) {
                    cuboid([4.0e-2, 4.0e-2, 2.2]);
                  }
                  translate([4, 0, 0]) {
                    cuboid([4.0e-2, 4.0e-2, 0.2]);
                  }
                }
                translate([0, 0, 0.125]) {
                  rotate([0, 0, 15]) {
                    hull() {
                      translate([3.02, 0, 0]) {
                        cuboid([4.0e-2, 4.0e-2, 2.2]);
                      }
                      translate([4, 0, 0]) {
                        cuboid([4.0e-2, 4.0e-2, 0.2]);
                      }
                    }
                  }
                }
              }
            }
          }
          translate([0, 0, -17.125]) {
            rotate([0, 0, -2055]) {
              hull() {
                hull() {
                  translate([3.02, 0, 0]) {
                    cuboid([4.0e-2, 4.0e-2, 2.2]);
                  }
                  translate([4, 0, 0]) {
                    cuboid([4.0e-2, 4.0e-2, 0.2]);
                  }
                }
                translate([0, 0, 0.125]) {
                  rotate([0, 0, 15]) {
                    hull() {
                      translate([3.02, 0, 0]) {
                        cuboid([4.0e-2, 4.0e-2, 2.2]);
                      }
                      translate([4, 0, 0]) {
                        cuboid([4.0e-2, 4.0e-2, 0.2]);
                      }
                    }
                  }
                }
              }
            }
          }
          translate([0, 0, -17]) {
            rotate([0, 0, -2040]) {
              hull() {
                hull() {
                  translate([3.02, 0, 0]) {
                    cuboid([4.0e-2, 4.0e-2, 2.2]);
                  }
                  translate([4, 0, 0]) {
                    cuboid([4.0e-2, 4.0e-2, 0.2]);
                  }
                }
                translate([0, 0, 0.125]) {
                  rotate([0, 0, 15]) {
                    hull() {
                      translate([3.02, 0, 0]) {
                        cuboid([4.0e-2, 4.0e-2, 2.2]);
                      }
                      translate([4, 0, 0]) {
                        cuboid([4.0e-2, 4.0e-2, 0.2]);
                      }
                    }
                  }
                }
              }
            }
          }
          translate([0, 0, -16.875]) {
            rotate([0, 0, -2025]) {
              hull() {
                hull() {
                  translate([3.02, 0, 0]) {
                    cuboid([4.0e-2, 4.0e-2, 2.2]);
                  }
                  translate([4, 0, 0]) {
                    cuboid([4.0e-2, 4.0e-2, 0.2]);
                  }
                }
                translate([0, 0, 0.125]) {
                  rotate([0, 0, 15]) {
                    hull() {
                      translate([3.02, 0, 0]) {
                        cuboid([4.0e-2, 4.0e-2, 2.2]);
                      }
                      translate([4, 0, 0]) {
                        cuboid([4.0e-2, 4.0e-2, 0.2]);
                      }
                    }
                  }
                }
              }
            }
          }
          translate([0, 0, -16.75]) {
            rotate([0, 0, -2010]) {
              hull() {
                hull() {
                  translate([3.02, 0, 0]) {
                    cuboid([4.0e-2, 4.0e-2, 2.2]);
                  }
                  translate([4, 0, 0]) {
                    cuboid([4.0e-2, 4.0e-2, 0.2]);
                  }
                }
                translate([0, 0, 0.125]) {
                  rotate([0, 0, 15]) {
                    hull() {
                      translate([3.02, 0, 0]) {
                        cuboid([4.0e-2, 4.0e-2, 2.2]);
                      }
                      translate([4, 0, 0]) {
                        cuboid([4.0e-2, 4.0e-2, 0.2]);
                      }
                    }
                  }
                }
              }
            }
          }
          translate([0, 0, -16.625]) {
            rotate([0, 0, -1995]) {
              hull() {
                hull() {
                  translate([3.02, 0, 0]) {
                    cuboid([4.0e-2, 4.0e-2, 2.2]);
                  }
                  translate([4, 0, 0]) {
                    cuboid([4.0e-2, 4.0e-2, 0.2]);
                  }
                }
                translate([0, 0, 0.125]) {
                  rotate([0, 0, 15]) {
                    hull() {
                      translate([3.02, 0, 0]) {
                        cuboid([4.0e-2, 4.0e-2, 2.2]);
                      }
                      translate([4, 0, 0]) {
                        cuboid([4.0e-2, 4.0e-2, 0.2]);
                      }
                    }
                  }
                }
              }
            }
          }
          translate([0, 0, -16.5]) {
            rotate([0, 0, -1980]) {
              hull() {
                hull() {
                  translate([3.02, 0, 0]) {
                    cuboid([4.0e-2, 4.0e-2, 2.2]);
                  }
                  translate([4, 0, 0]) {
                    cuboid([4.0e-2, 4.0e-2, 0.2]);
                  }
                }
                translate([0, 0, 0.125]) {
                  rotate([0, 0, 15]) {
                    hull() {
                      translate([3.02, 0, 0]) {
                        cuboid([4.0e-2, 4.0e-2, 2.2]);
                      }
                      translate([4, 0, 0]) {
                        cuboid([4.0e-2, 4.0e-2, 0.2]);
                      }
                    }
                  }
                }
              }
            }
          }
          translate([0, 0, -16.375]) {
            rotate([0, 0, -1965]) {
              hull() {
                hull() {
                  translate([3.02, 0, 0]) {
                    cuboid([4.0e-2, 4.0e-2, 2.2]);
                  }
                  translate([4, 0, 0]) {
                    cuboid([4.0e-2, 4.0e-2, 0.2]);
                  }
                }
                translate([0, 0, 0.125]) {
                  rotate([0, 0, 15]) {
                    hull() {
                      translate([3.02, 0, 0]) {
                        cuboid([4.0e-2, 4.0e-2, 2.2]);
                      }
                      translate([4, 0, 0]) {
                        cuboid([4.0e-2, 4.0e-2, 0.2]);
                      }
                    }
                  }
                }
              }
            }
          }
          translate([0, 0, -16.25]) {
            rotate([0, 0, -1950]) {
              hull() {
                hull() {
                  translate([3.02, 0, 0]) {
                    cuboid([4.0e-2, 4.0e-2, 2.2]);
                  }
                  translate([4, 0, 0]) {
                    cuboid([4.0e-2, 4.0e-2, 0.2]);
                  }
                }
                translate([0, 0, 0.125]) {
                  rotate([0, 0, 15]) {
                    hull() {
                      translate([3.02, 0, 0]) {
                        cuboid([4.0e-2, 4.0e-2, 2.2]);
                      }
                      translate([4, 0, 0]) {
                        cuboid([4.0e-2, 4.0e-2, 0.2]);
                      }
                    }
                  }
                }
              }
            }
          }
          translate([0, 0, -16.125]) {
            rotate([0, 0, -1935]) {
              hull() {
                hull() {
                  translate([3.02, 0, 0]) {
                    cuboid([4.0e-2, 4.0e-2, 2.2]);
                  }
                  translate([4, 0, 0]) {
                    cuboid([4.0e-2, 4.0e-2, 0.2]);
                  }
                }
                translate([0, 0, 0.125]) {
                  rotate([0, 0, 15]) {
                    hull() {
                      translate([3.02, 0, 0]) {
                        cuboid([4.0e-2, 4.0e-2, 2.2]);
                      }
                      translate([4, 0, 0]) {
                        cuboid([4.0e-2, 4.0e-2, 0.2]);
                      }
                    }
                  }
                }
              }
            }
          }
          translate([0, 0, -16]) {
            rotate([0, 0, -1920]) {
              hull() {
                hull() {
                  translate([3.02, 0, 0]) {
                    cuboid([4.0e-2, 4.0e-2, 2.2]);
                  }
                  translate([4, 0, 0]) {
                    cuboid([4.0e-2, 4.0e-2, 0.2]);
                  }
                }
                translate([0, 0, 0.125]) {
                  rotate([0, 0, 15]) {
                    hull() {
                      translate([3.02, 0, 0]) {
                        cuboid([4.0e-2, 4.0e-2, 2.2]);
                      }
                      translate([4, 0, 0]) {
                        cuboid([4.0e-2, 4.0e-2, 0.2]);
                      }
                    }
                  }
                }
              }
            }
          }
          translate([0, 0, -15.875]) {
            rotate([0, 0, -1905]) {
              hull() {
                hull() {
                  translate([3.02, 0, 0]) {
                    cuboid([4.0e-2, 4.0e-2, 2.2]);
                  }
                  translate([4, 0, 0]) {
                    cuboid([4.0e-2, 4.0e-2, 0.2]);
                  }
                }
                translate([0, 0, 0.125]) {
                  rotate([0, 0, 15]) {
                    hull() {
                      translate([3.02, 0, 0]) {
                        cuboid([4.0e-2, 4.0e-2, 2.2]);
                      }
                      translate([4, 0, 0]) {
                        cuboid([4.0e-2, 4.0e-2, 0.2]);
                      }
                    }
                  }
                }
              }
            }
          }
          translate([0, 0, -15.75]) {
            rotate([0, 0, -1890]) {
              hull() {
                hull() {
                  translate([3.02, 0, 0]) {
                    cuboid([4.0e-2, 4.0e-2, 2.2]);
                  }
                  translate([4, 0, 0]) {
                    cuboid([4.0e-2, 4.0e-2, 0.2]);
                  }
                }
                translate([0, 0, 0.125]) {
                  rotate([0, 0, 15]) {
                    hull() {
                      translate([3.02, 0, 0]) {
                        cuboid([4.0e-2, 4.0e-2, 2.2]);
                      }
                      translate([4, 0, 0]) {
                        cuboid([4.0e-2, 4.0e-2, 0.2]);
                      }
                    }
                  }
                }
              }
            }
          }
          translate([0, 0, -15.625]) {
            rotate([0, 0, -1875]) {
              hull() {
                hull() {
                  translate([3.02, 0, 0]) {
                    cuboid([4.0e-2, 4.0e-2, 2.2]);
                  }
                  translate([4, 0, 0]) {
                    cuboid([4.0e-2, 4.0e-2, 0.2]);
                  }
                }
                translate([0, 0, 0.125]) {
                  rotate([0, 0, 15]) {
                    hull() {
                      translate([3.02, 0, 0]) {
                        cuboid([4.0e-2, 4.0e-2, 2.2]);
                      }
                      translate([4, 0, 0]) {
                        cuboid([4.0e-2, 4.0e-2, 0.2]);
                      }
                    }
                  }
                }
              }
            }
          }
          translate([0, 0, -15.5]) {
            rotate([0, 0, -1860]) {
              hull() {
                hull() {
                  translate([3.02, 0, 0]) {
                    cuboid([4.0e-2, 4.0e-2, 2.2]);
                  }
                  translate([4, 0, 0]) {
                    cuboid([4.0e-2, 4.0e-2, 0.2]);
                  }
                }
                translate([0, 0, 0.125]) {
                  rotate([0, 0, 15]) {
                    hull() {
                      translate([3.02, 0, 0]) {
                        cuboid([4.0e-2, 4.0e-2, 2.2]);
                      }
                      translate([4, 0, 0]) {
                        cuboid([4.0e-2, 4.0e-2, 0.2]);
                      }
                    }
                  }
                }
              }
            }
          }
          translate([0, 0, -15.375]) {
            rotate([0, 0, -1845]) {
              hull() {
                hull() {
                  translate([3.02, 0, 0]) {
                    cuboid([4.0e-2, 4.0e-2, 2.2]);
                  }
                  translate([4, 0, 0]) {
                    cuboid([4.0e-2, 4.0e-2, 0.2]);
                  }
                }
                translate([0, 0, 0.125]) {
                  rotate([0, 0, 15]) {
                    hull() {
                      translate([3.02, 0, 0]) {
                        cuboid([4.0e-2, 4.0e-2, 2.2]);
                      }
                      translate([4, 0, 0]) {
                        cuboid([4.0e-2, 4.0e-2, 0.2]);
                      }
                    }
                  }
                }
              }
            }
          }
          translate([0, 0, -15.25]) {
            rotate([0, 0, -1830]) {
              hull() {
                hull() {
                  translate([3.02, 0, 0]) {
                    cuboid([4.0e-2, 4.0e-2, 2.2]);
                  }
                  translate([4, 0, 0]) {
                    cuboid([4.0e-2, 4.0e-2, 0.2]);
                  }
                }
                translate([0, 0, 0.125]) {
                  rotate([0, 0, 15]) {
                    hull() {
                      translate([3.02, 0, 0]) {
                        cuboid([4.0e-2, 4.0e-2, 2.2]);
                      }
                      translate([4, 0, 0]) {
                        cuboid([4.0e-2, 4.0e-2, 0.2]);
                      }
                    }
                  }
                }
              }
            }
          }
          translate([0, 0, -15.125]) {
            rotate([0, 0, -1815]) {
              hull() {
                hull() {
                  translate([3.02, 0, 0]) {
                    cuboid([4.0e-2, 4.0e-2, 2.2]);
                  }
                  translate([4, 0, 0]) {
                    cuboid([4.0e-2, 4.0e-2, 0.2]);
                  }
                }
                translate([0, 0, 0.125]) {
                  rotate([0, 0, 15]) {
                    hull() {
                      translate([3.02, 0, 0]) {
                        cuboid([4.0e-2, 4.0e-2, 2.2]);
                      }
                      translate([4, 0, 0]) {
                        cuboid([4.0e-2, 4.0e-2, 0.2]);
                      }
                    }
                  }
                }
              }
            }
          }
          translate([0, 0, -15]) {
            rotate([0, 0, -1800]) {
              hull() {
                hull() {
                  translate([3.02, 0, 0]) {
                    cuboid([4.0e-2, 4.0e-2, 2.2]);
                  }
                  translate([4, 0, 0]) {
                    cuboid([4.0e-2, 4.0e-2, 0.2]);
                  }
                }
                translate([0, 0, 0.125]) {
                  rotate([0, 0, 15]) {
                    hull() {
                      translate([3.02, 0, 0]) {
                        cuboid([4.0e-2, 4.0e-2, 2.2]);
                      }
                      translate([4, 0, 0]) {
                        cuboid([4.0e-2, 4.0e-2, 0.2]);
                      }
                    }
                  }
                }
              }
            }
          }
          translate([0, 0, -14.875]) {
            rotate([0, 0, -1785]) {
              hull() {
                hull() {
                  translate([3.02, 0, 0]) {
                    cuboid([4.0e-2, 4.0e-2, 2.2]);
                  }
                  translate([4, 0, 0]) {
                    cuboid([4.0e-2, 4.0e-2, 0.2]);
                  }
                }
                translate([0, 0, 0.125]) {
                  rotate([0, 0, 15]) {
                    hull() {
                      translate([3.02, 0, 0]) {
                        cuboid([4.0e-2, 4.0e-2, 2.2]);
                      }
                      translate([4, 0, 0]) {
                        cuboid([4.0e-2, 4.0e-2, 0.2]);
                      }
                    }
                  }
                }
              }
            }
          }
          translate([0, 0, -14.75]) {
            rotate([0, 0, -1770]) {
              hull() {
                hull() {
                  translate([3.02, 0, 0]) {
                    cuboid([4.0e-2, 4.0e-2, 2.2]);
                  }
                  translate([4, 0, 0]) {
                    cuboid([4.0e-2, 4.0e-2, 0.2]);
                  }
                }
                translate([0, 0, 0.125]) {
                  rotate([0, 0, 15]) {
                    hull() {
                      translate([3.02, 0, 0]) {
                        cuboid([4.0e-2, 4.0e-2, 2.2]);
                      }
                      translate([4, 0, 0]) {
                        cuboid([4.0e-2, 4.0e-2, 0.2]);
                      }
                    }
                  }
                }
              }
            }
          }
          translate([0, 0, -14.625]) {
            rotate([0, 0, -1755]) {
              hull() {
                hull() {
                  translate([3.02, 0, 0]) {
                    cuboid([4.0e-2, 4.0e-2, 2.2]);
                  }
                  translate([4, 0, 0]) {
                    cuboid([4.0e-2, 4.0e-2, 0.2]);
                  }
                }
                translate([0, 0, 0.125]) {
                  rotate([0, 0, 15]) {
                    hull() {
                      translate([3.02, 0, 0]) {
                        cuboid([4.0e-2, 4.0e-2, 2.2]);
                      }
                      translate([4, 0, 0]) {
                        cuboid([4.0e-2, 4.0e-2, 0.2]);
                      }
                    }
                  }
                }
              }
            }
          }
          translate([0, 0, -14.5]) {
            rotate([0, 0, -1740]) {
              hull() {
                hull() {
                  translate([3.02, 0, 0]) {
                    cuboid([4.0e-2, 4.0e-2, 2.2]);
                  }
                  translate([4, 0, 0]) {
                    cuboid([4.0e-2, 4.0e-2, 0.2]);
                  }
                }
                translate([0, 0, 0.125]) {
                  rotate([0, 0, 15]) {
                    hull() {
                      translate([3.02, 0, 0]) {
                        cuboid([4.0e-2, 4.0e-2, 2.2]);
                      }
                      translate([4, 0, 0]) {
                        cuboid([4.0e-2, 4.0e-2, 0.2]);
                      }
                    }
                  }
                }
              }
            }
          }
          translate([0, 0, -14.375]) {
            rotate([0, 0, -1725]) {
              hull() {
                hull() {
                  translate([3.02, 0, 0]) {
                    cuboid([4.0e-2, 4.0e-2, 2.2]);
                  }
                  translate([4, 0, 0]) {
                    cuboid([4.0e-2, 4.0e-2, 0.2]);
                  }
                }
                translate([0, 0, 0.125]) {
                  rotate([0, 0, 15]) {
                    hull() {
                      translate([3.02, 0, 0]) {
                        cuboid([4.0e-2, 4.0e-2, 2.2]);
                      }
                      translate([4, 0, 0]) {
                        cuboid([4.0e-2, 4.0e-2, 0.2]);
                      }
                    }
                  }
                }
              }
            }
          }
          translate([0, 0, -14.25]) {
            rotate([0, 0, -1710]) {
              hull() {
                hull() {
                  translate([3.02, 0, 0]) {
                    cuboid([4.0e-2, 4.0e-2, 2.2]);
                  }
                  translate([4, 0, 0]) {
                    cuboid([4.0e-2, 4.0e-2, 0.2]);
                  }
                }
                translate([0, 0, 0.125]) {
                  rotate([0, 0, 15]) {
                    hull() {
                      translate([3.02, 0, 0]) {
                        cuboid([4.0e-2, 4.0e-2, 2.2]);
                      }
                      translate([4, 0, 0]) {
                        cuboid([4.0e-2, 4.0e-2, 0.2]);
                      }
                    }
                  }
                }
              }
            }
          }
          translate([0, 0, -14.125]) {
            rotate([0, 0, -1695]) {
              hull() {
                hull() {
                  translate([3.02, 0, 0]) {
                    cuboid([4.0e-2, 4.0e-2, 2.2]);
                  }
                  translate([4, 0, 0]) {
                    cuboid([4.0e-2, 4.0e-2, 0.2]);
                  }
                }
                translate([0, 0, 0.125]) {
                  rotate([0, 0, 15]) {
                    hull() {
                      translate([3.02, 0, 0]) {
                        cuboid([4.0e-2, 4.0e-2, 2.2]);
                      }
                      translate([4, 0, 0]) {
                        cuboid([4.0e-2, 4.0e-2, 0.2]);
                      }
                    }
                  }
                }
              }
            }
          }
          translate([0, 0, -14]) {
            rotate([0, 0, -1680]) {
              hull() {
                hull() {
                  translate([3.02, 0, 0]) {
                    cuboid([4.0e-2, 4.0e-2, 2.2]);
                  }
                  translate([4, 0, 0]) {
                    cuboid([4.0e-2, 4.0e-2, 0.2]);
                  }
                }
                translate([0, 0, 0.125]) {
                  rotate([0, 0, 15]) {
                    hull() {
                      translate([3.02, 0, 0]) {
                        cuboid([4.0e-2, 4.0e-2, 2.2]);
                      }
                      translate([4, 0, 0]) {
                        cuboid([4.0e-2, 4.0e-2, 0.2]);
                      }
                    }
                  }
                }
              }
            }
          }
          translate([0, 0, -13.875]) {
            rotate([0, 0, -1665]) {
              hull() {
                hull() {
                  translate([3.02, 0, 0]) {
                    cuboid([4.0e-2, 4.0e-2, 2.2]);
                  }
                  translate([4, 0, 0]) {
                    cuboid([4.0e-2, 4.0e-2, 0.2]);
                  }
                }
                translate([0, 0, 0.125]) {
                  rotate([0, 0, 15]) {
                    hull() {
                      translate([3.02, 0, 0]) {
                        cuboid([4.0e-2, 4.0e-2, 2.2]);
                      }
                      translate([4, 0, 0]) {
                        cuboid([4.0e-2, 4.0e-2, 0.2]);
                      }
                    }
                  }
                }
              }
            }
          }
          translate([0, 0, -13.75]) {
            rotate([0, 0, -1650]) {
              hull() {
                hull() {
                  translate([3.02, 0, 0]) {
                    cuboid([4.0e-2, 4.0e-2, 2.2]);
                  }
                  translate([4, 0, 0]) {
                    cuboid([4.0e-2, 4.0e-2, 0.2]);
                  }
                }
                translate([0, 0, 0.125]) {
                  rotate([0, 0, 15]) {
                    hull() {
                      translate([3.02, 0, 0]) {
                        cuboid([4.0e-2, 4.0e-2, 2.2]);
                      }
                      translate([4, 0, 0]) {
                        cuboid([4.0e-2, 4.0e-2, 0.2]);
                      }
                    }
                  }
                }
              }
            }
          }
          translate([0, 0, -13.625]) {
            rotate([0, 0, -1635]) {
              hull() {
                hull() {
                  translate([3.02, 0, 0]) {
                    cuboid([4.0e-2, 4.0e-2, 2.2]);
                  }
                  translate([4, 0, 0]) {
                    cuboid([4.0e-2, 4.0e-2, 0.2]);
                  }
                }
                translate([0, 0, 0.125]) {
                  rotate([0, 0, 15]) {
                    hull() {
                      translate([3.02, 0, 0]) {
                        cuboid([4.0e-2, 4.0e-2, 2.2]);
                      }
                      translate([4, 0, 0]) {
                        cuboid([4.0e-2, 4.0e-2, 0.2]);
                      }
                    }
                  }
                }
              }
            }
          }
          translate([0, 0, -13.5]) {
            rotate([0, 0, -1620]) {
              hull() {
                hull() {
                  translate([3.02, 0, 0]) {
                    cuboid([4.0e-2, 4.0e-2, 2.2]);
                  }
                  translate([4, 0, 0]) {
                    cuboid([4.0e-2, 4.0e-2, 0.2]);
                  }
                }
                translate([0, 0, 0.125]) {
                  rotate([0, 0, 15]) {
                    hull() {
                      translate([3.02, 0, 0]) {
                        cuboid([4.0e-2, 4.0e-2, 2.2]);
                      }
                      translate([4, 0, 0]) {
                        cuboid([4.0e-2, 4.0e-2, 0.2]);
                      }
                    }
                  }
                }
              }
            }
          }
          translate([0, 0, -13.375]) {
            rotate([0, 0, -1605]) {
              hull() {
                hull() {
                  translate([3.02, 0, 0]) {
                    cuboid([4.0e-2, 4.0e-2, 2.2]);
                  }
                  translate([4, 0, 0]) {
                    cuboid([4.0e-2, 4.0e-2, 0.2]);
                  }
                }
                translate([0, 0, 0.125]) {
                  rotate([0, 0, 15]) {
                    hull() {
                      translate([3.02, 0, 0]) {
                        cuboid([4.0e-2, 4.0e-2, 2.2]);
                      }
                      translate([4, 0, 0]) {
                        cuboid([4.0e-2, 4.0e-2, 0.2]);
                      }
                    }
                  }
                }
              }
            }
          }
          translate([0, 0, -13.25]) {
            rotate([0, 0, -1590]) {
              hull() {
                hull() {
                  translate([3.02, 0, 0]) {
                    cuboid([4.0e-2, 4.0e-2, 2.2]);
                  }
                  translate([4, 0, 0]) {
                    cuboid([4.0e-2, 4.0e-2, 0.2]);
                  }
                }
                translate([0, 0, 0.125]) {
                  rotate([0, 0, 15]) {
                    hull() {
                      translate([3.02, 0, 0]) {
                        cuboid([4.0e-2, 4.0e-2, 2.2]);
                      }
                      translate([4, 0, 0]) {
                        cuboid([4.0e-2, 4.0e-2, 0.2]);
                      }
                    }
                  }
                }
              }
            }
          }
          translate([0, 0, -13.125]) {
            rotate([0, 0, -1575]) {
              hull() {
                hull() {
                  translate([3.02, 0, 0]) {
                    cuboid([4.0e-2, 4.0e-2, 2.2]);
                  }
                  translate([4, 0, 0]) {
                    cuboid([4.0e-2, 4.0e-2, 0.2]);
                  }
                }
                translate([0, 0, 0.125]) {
                  rotate([0, 0, 15]) {
                    hull() {
                      translate([3.02, 0, 0]) {
                        cuboid([4.0e-2, 4.0e-2, 2.2]);
                      }
                      translate([4, 0, 0]) {
                        cuboid([4.0e-2, 4.0e-2, 0.2]);
                      }
                    }
                  }
                }
              }
            }
          }
          translate([0, 0, -13]) {
            rotate([0, 0, -1560]) {
              hull() {
                hull() {
                  translate([3.02, 0, 0]) {
                    cuboid([4.0e-2, 4.0e-2, 2.2]);
                  }
                  translate([4, 0, 0]) {
                    cuboid([4.0e-2, 4.0e-2, 0.2]);
                  }
                }
                translate([0, 0, 0.125]) {
                  rotate([0, 0, 15]) {
                    hull() {
                      translate([3.02, 0, 0]) {
                        cuboid([4.0e-2, 4.0e-2, 2.2]);
                      }
                      translate([4, 0, 0]) {
                        cuboid([4.0e-2, 4.0e-2, 0.2]);
                      }
                    }
                  }
                }
              }
            }
          }
          translate([0, 0, -12.875]) {
            rotate([0, 0, -1545]) {
              hull() {
                hull() {
                  translate([3.02, 0, 0]) {
                    cuboid([4.0e-2, 4.0e-2, 2.2]);
                  }
                  translate([4, 0, 0]) {
                    cuboid([4.0e-2, 4.0e-2, 0.2]);
                  }
                }
                translate([0, 0, 0.125]) {
                  rotate([0, 0, 15]) {
                    hull() {
                      translate([3.02, 0, 0]) {
                        cuboid([4.0e-2, 4.0e-2, 2.2]);
                      }
                      translate([4, 0, 0]) {
                        cuboid([4.0e-2, 4.0e-2, 0.2]);
                      }
                    }
                  }
                }
              }
            }
          }
          translate([0, 0, -12.75]) {
            rotate([0, 0, -1530]) {
              hull() {
                hull() {
                  translate([3.02, 0, 0]) {
                    cuboid([4.0e-2, 4.0e-2, 2.2]);
                  }
                  translate([4, 0, 0]) {
                    cuboid([4.0e-2, 4.0e-2, 0.2]);
                  }
                }
                translate([0, 0, 0.125]) {
                  rotate([0, 0, 15]) {
                    hull() {
                      translate([3.02, 0, 0]) {
                        cuboid([4.0e-2, 4.0e-2, 2.2]);
                      }
                      translate([4, 0, 0]) {
                        cuboid([4.0e-2, 4.0e-2, 0.2]);
                      }
                    }
                  }
                }
              }
            }
          }
          translate([0, 0, -12.625]) {
            rotate([0, 0, -1515]) {
              hull() {
                hull() {
                  translate([3.02, 0, 0]) {
                    cuboid([4.0e-2, 4.0e-2, 2.2]);
                  }
                  translate([4, 0, 0]) {
                    cuboid([4.0e-2, 4.0e-2, 0.2]);
                  }
                }
                translate([0, 0, 0.125]) {
                  rotate([0, 0, 15]) {
                    hull() {
                      translate([3.02, 0, 0]) {
                        cuboid([4.0e-2, 4.0e-2, 2.2]);
                      }
                      translate([4, 0, 0]) {
                        cuboid([4.0e-2, 4.0e-2, 0.2]);
                      }
                    }
                  }
                }
              }
            }
          }
          translate([0, 0, -12.5]) {
            rotate([0, 0, -1500]) {
              hull() {
                hull() {
                  translate([3.02, 0, 0]) {
                    cuboid([4.0e-2, 4.0e-2, 2.2]);
                  }
                  translate([4, 0, 0]) {
                    cuboid([4.0e-2, 4.0e-2, 0.2]);
                  }
                }
                translate([0, 0, 0.125]) {
                  rotate([0, 0, 15]) {
                    hull() {
                      translate([3.02, 0, 0]) {
                        cuboid([4.0e-2, 4.0e-2, 2.2]);
                      }
                      translate([4, 0, 0]) {
                        cuboid([4.0e-2, 4.0e-2, 0.2]);
                      }
                    }
                  }
                }
              }
            }
          }
          translate([0, 0, -12.375]) {
            rotate([0, 0, -1485]) {
              hull() {
                hull() {
                  translate([3.02, 0, 0]) {
                    cuboid([4.0e-2, 4.0e-2, 2.2]);
                  }
                  translate([4, 0, 0]) {
                    cuboid([4.0e-2, 4.0e-2, 0.2]);
                  }
                }
                translate([0, 0, 0.125]) {
                  rotate([0, 0, 15]) {
                    hull() {
                      translate([3.02, 0, 0]) {
                        cuboid([4.0e-2, 4.0e-2, 2.2]);
                      }
                      translate([4, 0, 0]) {
                        cuboid([4.0e-2, 4.0e-2, 0.2]);
                      }
                    }
                  }
                }
              }
            }
          }
          translate([0, 0, -12.25]) {
            rotate([0, 0, -1470]) {
              hull() {
                hull() {
                  translate([3.02, 0, 0]) {
                    cuboid([4.0e-2, 4.0e-2, 2.2]);
                  }
                  translate([4, 0, 0]) {
                    cuboid([4.0e-2, 4.0e-2, 0.2]);
                  }
                }
                translate([0, 0, 0.125]) {
                  rotate([0, 0, 15]) {
                    hull() {
                      translate([3.02, 0, 0]) {
                        cuboid([4.0e-2, 4.0e-2, 2.2]);
                      }
                      translate([4, 0, 0]) {
                        cuboid([4.0e-2, 4.0e-2, 0.2]);
                      }
                    }
                  }
                }
              }
            }
          }
          translate([0, 0, -12.125]) {
            rotate([0, 0, -1455]) {
              hull() {
                hull() {
                  translate([3.02, 0, 0]) {
                    cuboid([4.0e-2, 4.0e-2, 2.2]);
                  }
                  translate([4, 0, 0]) {
                    cuboid([4.0e-2, 4.0e-2, 0.2]);
                  }
                }
                translate([0, 0, 0.125]) {
                  rotate([0, 0, 15]) {
                    hull() {
                      translate([3.02, 0, 0]) {
                        cuboid([4.0e-2, 4.0e-2, 2.2]);
                      }
                      translate([4, 0, 0]) {
                        cuboid([4.0e-2, 4.0e-2, 0.2]);
                      }
                    }
                  }
                }
              }
            }
          }
          translate([0, 0, -12]) {
            rotate([0, 0, -1440]) {
              hull() {
                hull() {
                  translate([3.02, 0, 0]) {
                    cuboid([4.0e-2, 4.0e-2, 2.2]);
                  }
                  translate([4, 0, 0]) {
                    cuboid([4.0e-2, 4.0e-2, 0.2]);
                  }
                }
                translate([0, 0, 0.125]) {
                  rotate([0, 0, 15]) {
                    hull() {
                      translate([3.02, 0, 0]) {
                        cuboid([4.0e-2, 4.0e-2, 2.2]);
                      }
                      translate([4, 0, 0]) {
                        cuboid([4.0e-2, 4.0e-2, 0.2]);
                      }
                    }
                  }
                }
              }
            }
          }
          translate([0, 0, -11.875]) {
            rotate([0, 0, -1425]) {
              hull() {
                hull() {
                  translate([3.02, 0, 0]) {
                    cuboid([4.0e-2, 4.0e-2, 2.2]);
                  }
                  translate([4, 0, 0]) {
                    cuboid([4.0e-2, 4.0e-2, 0.2]);
                  }
                }
                translate([0, 0, 0.125]) {
                  rotate([0, 0, 15]) {
                    hull() {
                      translate([3.02, 0, 0]) {
                        cuboid([4.0e-2, 4.0e-2, 2.2]);
                      }
                      translate([4, 0, 0]) {
                        cuboid([4.0e-2, 4.0e-2, 0.2]);
                      }
                    }
                  }
                }
              }
            }
          }
          translate([0, 0, -11.75]) {
            rotate([0, 0, -1410]) {
              hull() {
                hull() {
                  translate([3.02, 0, 0]) {
                    cuboid([4.0e-2, 4.0e-2, 2.2]);
                  }
                  translate([4, 0, 0]) {
                    cuboid([4.0e-2, 4.0e-2, 0.2]);
                  }
                }
                translate([0, 0, 0.125]) {
                  rotate([0, 0, 15]) {
                    hull() {
                      translate([3.02, 0, 0]) {
                        cuboid([4.0e-2, 4.0e-2, 2.2]);
                      }
                      translate([4, 0, 0]) {
                        cuboid([4.0e-2, 4.0e-2, 0.2]);
                      }
                    }
                  }
                }
              }
            }
          }
          translate([0, 0, -11.625]) {
            rotate([0, 0, -1395]) {
              hull() {
                hull() {
                  translate([3.02, 0, 0]) {
                    cuboid([4.0e-2, 4.0e-2, 2.2]);
                  }
                  translate([4, 0, 0]) {
                    cuboid([4.0e-2, 4.0e-2, 0.2]);
                  }
                }
                translate([0, 0, 0.125]) {
                  rotate([0, 0, 15]) {
                    hull() {
                      translate([3.02, 0, 0]) {
                        cuboid([4.0e-2, 4.0e-2, 2.2]);
                      }
                      translate([4, 0, 0]) {
                        cuboid([4.0e-2, 4.0e-2, 0.2]);
                      }
                    }
                  }
                }
              }
            }
          }
          translate([0, 0, -11.5]) {
            rotate([0, 0, -1380]) {
              hull() {
                hull() {
                  translate([3.02, 0, 0]) {
                    cuboid([4.0e-2, 4.0e-2, 2.2]);
                  }
                  translate([4, 0, 0]) {
                    cuboid([4.0e-2, 4.0e-2, 0.2]);
                  }
                }
                translate([0, 0, 0.125]) {
                  rotate([0, 0, 15]) {
                    hull() {
                      translate([3.02, 0, 0]) {
                        cuboid([4.0e-2, 4.0e-2, 2.2]);
                      }
                      translate([4, 0, 0]) {
                        cuboid([4.0e-2, 4.0e-2, 0.2]);
                      }
                    }
                  }
                }
              }
            }
          }
          translate([0, 0, -11.375]) {
            rotate([0, 0, -1365]) {
              hull() {
                hull() {
                  translate([3.02, 0, 0]) {
                    cuboid([4.0e-2, 4.0e-2, 2.2]);
                  }
                  translate([4, 0, 0]) {
                    cuboid([4.0e-2, 4.0e-2, 0.2]);
                  }
                }
                translate([0, 0, 0.125]) {
                  rotate([0, 0, 15]) {
                    hull() {
                      translate([3.02, 0, 0]) {
                        cuboid([4.0e-2, 4.0e-2, 2.2]);
                      }
                      translate([4, 0, 0]) {
                        cuboid([4.0e-2, 4.0e-2, 0.2]);
                      }
                    }
                  }
                }
              }
            }
          }
          translate([0, 0, -11.25]) {
            rotate([0, 0, -1350]) {
              hull() {
                hull() {
                  translate([3.02, 0, 0]) {
                    cuboid([4.0e-2, 4.0e-2, 2.2]);
                  }
                  translate([4, 0, 0]) {
                    cuboid([4.0e-2, 4.0e-2, 0.2]);
                  }
                }
                translate([0, 0, 0.125]) {
                  rotate([0, 0, 15]) {
                    hull() {
                      translate([3.02, 0, 0]) {
                        cuboid([4.0e-2, 4.0e-2, 2.2]);
                      }
                      translate([4, 0, 0]) {
                        cuboid([4.0e-2, 4.0e-2, 0.2]);
                      }
                    }
                  }
                }
              }
            }
          }
          translate([0, 0, -11.125]) {
            rotate([0, 0, -1335]) {
              hull() {
                hull() {
                  translate([3.02, 0, 0]) {
                    cuboid([4.0e-2, 4.0e-2, 2.2]);
                  }
                  translate([4, 0, 0]) {
                    cuboid([4.0e-2, 4.0e-2, 0.2]);
                  }
                }
                translate([0, 0, 0.125]) {
                  rotate([0, 0, 15]) {
                    hull() {
                      translate([3.02, 0, 0]) {
                        cuboid([4.0e-2, 4.0e-2, 2.2]);
                      }
                      translate([4, 0, 0]) {
                        cuboid([4.0e-2, 4.0e-2, 0.2]);
                      }
                    }
                  }
                }
              }
            }
          }
          translate([0, 0, -11]) {
            rotate([0, 0, -1320]) {
              hull() {
                hull() {
                  translate([3.02, 0, 0]) {
                    cuboid([4.0e-2, 4.0e-2, 2.2]);
                  }
                  translate([4, 0, 0]) {
                    cuboid([4.0e-2, 4.0e-2, 0.2]);
                  }
                }
                translate([0, 0, 0.125]) {
                  rotate([0, 0, 15]) {
                    hull() {
                      translate([3.02, 0, 0]) {
                        cuboid([4.0e-2, 4.0e-2, 2.2]);
                      }
                      translate([4, 0, 0]) {
                        cuboid([4.0e-2, 4.0e-2, 0.2]);
                      }
                    }
                  }
                }
              }
            }
          }
          translate([0, 0, -10.875]) {
            rotate([0, 0, -1305]) {
              hull() {
                hull() {
                  translate([3.02, 0, 0]) {
                    cuboid([4.0e-2, 4.0e-2, 2.2]);
                  }
                  translate([4, 0, 0]) {
                    cuboid([4.0e-2, 4.0e-2, 0.2]);
                  }
                }
                translate([0, 0, 0.125]) {
                  rotate([0, 0, 15]) {
                    hull() {
                      translate([3.02, 0, 0]) {
                        cuboid([4.0e-2, 4.0e-2, 2.2]);
                      }
                      translate([4, 0, 0]) {
                        cuboid([4.0e-2, 4.0e-2, 0.2]);
                      }
                    }
                  }
                }
              }
            }
          }
          translate([0, 0, -10.75]) {
            rotate([0, 0, -1290]) {
              hull() {
                hull() {
                  translate([3.02, 0, 0]) {
                    cuboid([4.0e-2, 4.0e-2, 2.2]);
                  }
                  translate([4, 0, 0]) {
                    cuboid([4.0e-2, 4.0e-2, 0.2]);
                  }
                }
                translate([0, 0, 0.125]) {
                  rotate([0, 0, 15]) {
                    hull() {
                      translate([3.02, 0, 0]) {
                        cuboid([4.0e-2, 4.0e-2, 2.2]);
                      }
                      translate([4, 0, 0]) {
                        cuboid([4.0e-2, 4.0e-2, 0.2]);
                      }
                    }
                  }
                }
              }
            }
          }
          translate([0, 0, -10.625]) {
            rotate([0, 0, -1275]) {
              hull() {
                hull() {
                  translate([3.02, 0, 0]) {
                    cuboid([4.0e-2, 4.0e-2, 2.2]);
                  }
                  translate([4, 0, 0]) {
                    cuboid([4.0e-2, 4.0e-2, 0.2]);
                  }
                }
                translate([0, 0, 0.125]) {
                  rotate([0, 0, 15]) {
                    hull() {
                      translate([3.02, 0, 0]) {
                        cuboid([4.0e-2, 4.0e-2, 2.2]);
                      }
                      translate([4, 0, 0]) {
                        cuboid([4.0e-2, 4.0e-2, 0.2]);
                      }
                    }
                  }
                }
              }
            }
          }
          translate([0, 0, -10.5]) {
            rotate([0, 0, -1260]) {
              hull() {
                hull() {
                  translate([3.02, 0, 0]) {
                    cuboid([4.0e-2, 4.0e-2, 2.2]);
                  }
                  translate([4, 0, 0]) {
                    cuboid([4.0e-2, 4.0e-2, 0.2]);
                  }
                }
                translate([0, 0, 0.125]) {
                  rotate([0, 0, 15]) {
                    hull() {
                      translate([3.02, 0, 0]) {
                        cuboid([4.0e-2, 4.0e-2, 2.2]);
                      }
                      translate([4, 0, 0]) {
                        cuboid([4.0e-2, 4.0e-2, 0.2]);
                      }
                    }
                  }
                }
              }
            }
          }
          translate([0, 0, -10.375]) {
            rotate([0, 0, -1245]) {
              hull() {
                hull() {
                  translate([3.02, 0, 0]) {
                    cuboid([4.0e-2, 4.0e-2, 2.2]);
                  }
                  translate([4, 0, 0]) {
                    cuboid([4.0e-2, 4.0e-2, 0.2]);
                  }
                }
                translate([0, 0, 0.125]) {
                  rotate([0, 0, 15]) {
                    hull() {
                      translate([3.02, 0, 0]) {
                        cuboid([4.0e-2, 4.0e-2, 2.2]);
                      }
                      translate([4, 0, 0]) {
                        cuboid([4.0e-2, 4.0e-2, 0.2]);
                      }
                    }
                  }
                }
              }
            }
          }
          translate([0, 0, -10.25]) {
            rotate([0, 0, -1230]) {
              hull() {
                hull() {
                  translate([3.02, 0, 0]) {
                    cuboid([4.0e-2, 4.0e-2, 2.2]);
                  }
                  translate([4, 0, 0]) {
                    cuboid([4.0e-2, 4.0e-2, 0.2]);
                  }
                }
                translate([0, 0, 0.125]) {
                  rotate([0, 0, 15]) {
                    hull() {
                      translate([3.02, 0, 0]) {
                        cuboid([4.0e-2, 4.0e-2, 2.2]);
                      }
                      translate([4, 0, 0]) {
                        cuboid([4.0e-2, 4.0e-2, 0.2]);
                      }
                    }
                  }
                }
              }
            }
          }
          translate([0, 0, -10.125]) {
            rotate([0, 0, -1215]) {
              hull() {
                hull() {
                  translate([3.02, 0, 0]) {
                    cuboid([4.0e-2, 4.0e-2, 2.2]);
                  }
                  translate([4, 0, 0]) {
                    cuboid([4.0e-2, 4.0e-2, 0.2]);
                  }
                }
                translate([0, 0, 0.125]) {
                  rotate([0, 0, 15]) {
                    hull() {
                      translate([3.02, 0, 0]) {
                        cuboid([4.0e-2, 4.0e-2, 2.2]);
                      }
                      translate([4, 0, 0]) {
                        cuboid([4.0e-2, 4.0e-2, 0.2]);
                      }
                    }
                  }
                }
              }
            }
          }
          translate([0, 0, -10]) {
            rotate([0, 0, -1200]) {
              hull() {
                hull() {
                  translate([3.02, 0, 0]) {
                    cuboid([4.0e-2, 4.0e-2, 2.2]);
                  }
                  translate([4, 0, 0]) {
                    cuboid([4.0e-2, 4.0e-2, 0.2]);
                  }
                }
                translate([0, 0, 0.125]) {
                  rotate([0, 0, 15]) {
                    hull() {
                      translate([3.02, 0, 0]) {
                        cuboid([4.0e-2, 4.0e-2, 2.2]);
                      }
                      translate([4, 0, 0]) {
                        cuboid([4.0e-2, 4.0e-2, 0.2]);
                      }
                    }
                  }
                }
              }
            }
          }
          translate([0, 0, -9.875]) {
            rotate([0, 0, -1185]) {
              hull() {
                hull() {
                  translate([3.02, 0, 0]) {
                    cuboid([4.0e-2, 4.0e-2, 2.2]);
                  }
                  translate([4, 0, 0]) {
                    cuboid([4.0e-2, 4.0e-2, 0.2]);
                  }
                }
                translate([0, 0, 0.125]) {
                  rotate([0, 0, 15]) {
                    hull() {
                      translate([3.02, 0, 0]) {
                        cuboid([4.0e-2, 4.0e-2, 2.2]);
                      }
                      translate([4, 0, 0]) {
                        cuboid([4.0e-2, 4.0e-2, 0.2]);
                      }
                    }
                  }
                }
              }
            }
          }
          translate([0, 0, -9.75]) {
            rotate([0, 0, -1170]) {
              hull() {
                hull() {
                  translate([3.02, 0, 0]) {
                    cuboid([4.0e-2, 4.0e-2, 2.2]);
                  }
                  translate([4, 0, 0]) {
                    cuboid([4.0e-2, 4.0e-2, 0.2]);
                  }
                }
                translate([0, 0, 0.125]) {
                  rotate([0, 0, 15]) {
                    hull() {
                      translate([3.02, 0, 0]) {
                        cuboid([4.0e-2, 4.0e-2, 2.2]);
                      }
                      translate([4, 0, 0]) {
                        cuboid([4.0e-2, 4.0e-2, 0.2]);
                      }
                    }
                  }
                }
              }
            }
          }
          translate([0, 0, -9.625]) {
            rotate([0, 0, -1155]) {
              hull() {
                hull() {
                  translate([3.02, 0, 0]) {
                    cuboid([4.0e-2, 4.0e-2, 2.2]);
                  }
                  translate([4, 0, 0]) {
                    cuboid([4.0e-2, 4.0e-2, 0.2]);
                  }
                }
                translate([0, 0, 0.125]) {
                  rotate([0, 0, 15]) {
                    hull() {
                      translate([3.02, 0, 0]) {
                        cuboid([4.0e-2, 4.0e-2, 2.2]);
                      }
                      translate([4, 0, 0]) {
                        cuboid([4.0e-2, 4.0e-2, 0.2]);
                      }
                    }
                  }
                }
              }
            }
          }
          translate([0, 0, -9.5]) {
            rotate([0, 0, -1140]) {
              hull() {
                hull() {
                  translate([3.02, 0, 0]) {
                    cuboid([4.0e-2, 4.0e-2, 2.2]);
                  }
                  translate([4, 0, 0]) {
                    cuboid([4.0e-2, 4.0e-2, 0.2]);
                  }
                }
                translate([0, 0, 0.125]) {
                  rotate([0, 0, 15]) {
                    hull() {
                      translate([3.02, 0, 0]) {
                        cuboid([4.0e-2, 4.0e-2, 2.2]);
                      }
                      translate([4, 0, 0]) {
                        cuboid([4.0e-2, 4.0e-2, 0.2]);
                      }
                    }
                  }
                }
              }
            }
          }
          translate([0, 0, -9.375]) {
            rotate([0, 0, -1125]) {
              hull() {
                hull() {
                  translate([3.02, 0, 0]) {
                    cuboid([4.0e-2, 4.0e-2, 2.2]);
                  }
                  translate([4, 0, 0]) {
                    cuboid([4.0e-2, 4.0e-2, 0.2]);
                  }
                }
                translate([0, 0, 0.125]) {
                  rotate([0, 0, 15]) {
                    hull() {
                      translate([3.02, 0, 0]) {
                        cuboid([4.0e-2, 4.0e-2, 2.2]);
                      }
                      translate([4, 0, 0]) {
                        cuboid([4.0e-2, 4.0e-2, 0.2]);
                      }
                    }
                  }
                }
              }
            }
          }
          translate([0, 0, -9.25]) {
            rotate([0, 0, -1110]) {
              hull() {
                hull() {
                  translate([3.02, 0, 0]) {
                    cuboid([4.0e-2, 4.0e-2, 2.2]);
                  }
                  translate([4, 0, 0]) {
                    cuboid([4.0e-2, 4.0e-2, 0.2]);
                  }
                }
                translate([0, 0, 0.125]) {
                  rotate([0, 0, 15]) {
                    hull() {
                      translate([3.02, 0, 0]) {
                        cuboid([4.0e-2, 4.0e-2, 2.2]);
                      }
                      translate([4, 0, 0]) {
                        cuboid([4.0e-2, 4.0e-2, 0.2]);
                      }
                    }
                  }
                }
              }
            }
          }
          translate([0, 0, -9.125]) {
            rotate([0, 0, -1095]) {
              hull() {
                hull() {
                  translate([3.02, 0, 0]) {
                    cuboid([4.0e-2, 4.0e-2, 2.2]);
                  }
                  translate([4, 0, 0]) {
                    cuboid([4.0e-2, 4.0e-2, 0.2]);
                  }
                }
                translate([0, 0, 0.125]) {
                  rotate([0, 0, 15]) {
                    hull() {
                      translate([3.02, 0, 0]) {
                        cuboid([4.0e-2, 4.0e-2, 2.2]);
                      }
                      translate([4, 0, 0]) {
                        cuboid([4.0e-2, 4.0e-2, 0.2]);
                      }
                    }
                  }
                }
              }
            }
          }
          translate([0, 0, -9]) {
            rotate([0, 0, -1080]) {
              hull() {
                hull() {
                  translate([3.02, 0, 0]) {
                    cuboid([4.0e-2, 4.0e-2, 2.2]);
                  }
                  translate([4, 0, 0]) {
                    cuboid([4.0e-2, 4.0e-2, 0.2]);
                  }
                }
                translate([0, 0, 0.125]) {
                  rotate([0, 0, 15]) {
                    hull() {
                      translate([3.02, 0, 0]) {
                        cuboid([4.0e-2, 4.0e-2, 2.2]);
                      }
                      translate([4, 0, 0]) {
                        cuboid([4.0e-2, 4.0e-2, 0.2]);
                      }
                    }
                  }
                }
              }
            }
          }
          translate([0, 0, -8.875]) {
            rotate([0, 0, -1065]) {
              hull() {
                hull() {
                  translate([3.02, 0, 0]) {
                    cuboid([4.0e-2, 4.0e-2, 2.2]);
                  }
                  translate([4, 0, 0]) {
                    cuboid([4.0e-2, 4.0e-2, 0.2]);
                  }
                }
                translate([0, 0, 0.125]) {
                  rotate([0, 0, 15]) {
                    hull() {
                      translate([3.02, 0, 0]) {
                        cuboid([4.0e-2, 4.0e-2, 2.2]);
                      }
                      translate([4, 0, 0]) {
                        cuboid([4.0e-2, 4.0e-2, 0.2]);
                      }
                    }
                  }
                }
              }
            }
          }
          translate([0, 0, -8.75]) {
            rotate([0, 0, -1050]) {
              hull() {
                hull() {
                  translate([3.02, 0, 0]) {
                    cuboid([4.0e-2, 4.0e-2, 2.2]);
                  }
                  translate([4, 0, 0]) {
                    cuboid([4.0e-2, 4.0e-2, 0.2]);
                  }
                }
                translate([0, 0, 0.125]) {
                  rotate([0, 0, 15]) {
                    hull() {
                      translate([3.02, 0, 0]) {
                        cuboid([4.0e-2, 4.0e-2, 2.2]);
                      }
                      translate([4, 0, 0]) {
                        cuboid([4.0e-2, 4.0e-2, 0.2]);
                      }
                    }
                  }
                }
              }
            }
          }
          translate([0, 0, -8.625]) {
            rotate([0, 0, -1035]) {
              hull() {
                hull() {
                  translate([3.02, 0, 0]) {
                    cuboid([4.0e-2, 4.0e-2, 2.2]);
                  }
                  translate([4, 0, 0]) {
                    cuboid([4.0e-2, 4.0e-2, 0.2]);
                  }
                }
                translate([0, 0, 0.125]) {
                  rotate([0, 0, 15]) {
                    hull() {
                      translate([3.02, 0, 0]) {
                        cuboid([4.0e-2, 4.0e-2, 2.2]);
                      }
                      translate([4, 0, 0]) {
                        cuboid([4.0e-2, 4.0e-2, 0.2]);
                      }
                    }
                  }
                }
              }
            }
          }
          translate([0, 0, -8.5]) {
            rotate([0, 0, -1020]) {
              hull() {
                hull() {
                  translate([3.02, 0, 0]) {
                    cuboid([4.0e-2, 4.0e-2, 2.2]);
                  }
                  translate([4, 0, 0]) {
                    cuboid([4.0e-2, 4.0e-2, 0.2]);
                  }
                }
                translate([0, 0, 0.125]) {
                  rotate([0, 0, 15]) {
                    hull() {
                      translate([3.02, 0, 0]) {
                        cuboid([4.0e-2, 4.0e-2, 2.2]);
                      }
                      translate([4, 0, 0]) {
                        cuboid([4.0e-2, 4.0e-2, 0.2]);
                      }
                    }
                  }
                }
              }
            }
          }
          translate([0, 0, -8.375]) {
            rotate([0, 0, -1005]) {
              hull() {
                hull() {
                  translate([3.02, 0, 0]) {
                    cuboid([4.0e-2, 4.0e-2, 2.2]);
                  }
                  translate([4, 0, 0]) {
                    cuboid([4.0e-2, 4.0e-2, 0.2]);
                  }
                }
                translate([0, 0, 0.125]) {
                  rotate([0, 0, 15]) {
                    hull() {
                      translate([3.02, 0, 0]) {
                        cuboid([4.0e-2, 4.0e-2, 2.2]);
                      }
                      translate([4, 0, 0]) {
                        cuboid([4.0e-2, 4.0e-2, 0.2]);
                      }
                    }
                  }
                }
              }
            }
          }
          translate([0, 0, -8.25]) {
            rotate([0, 0, -990]) {
              hull() {
                hull() {
                  translate([3.02, 0, 0]) {
                    cuboid([4.0e-2, 4.0e-2, 2.2]);
                  }
                  translate([4, 0, 0]) {
                    cuboid([4.0e-2, 4.0e-2, 0.2]);
                  }
                }
                translate([0, 0, 0.125]) {
                  rotate([0, 0, 15]) {
                    hull() {
                      translate([3.02, 0, 0]) {
                        cuboid([4.0e-2, 4.0e-2, 2.2]);
                      }
                      translate([4, 0, 0]) {
                        cuboid([4.0e-2, 4.0e-2, 0.2]);
                      }
                    }
                  }
                }
              }
            }
          }
          translate([0, 0, -8.125]) {
            rotate([0, 0, -975]) {
              hull() {
                hull() {
                  translate([3.02, 0, 0]) {
                    cuboid([4.0e-2, 4.0e-2, 2.2]);
                  }
                  translate([4, 0, 0]) {
                    cuboid([4.0e-2, 4.0e-2, 0.2]);
                  }
                }
                translate([0, 0, 0.125]) {
                  rotate([0, 0, 15]) {
                    hull() {
                      translate([3.02, 0, 0]) {
                        cuboid([4.0e-2, 4.0e-2, 2.2]);
                      }
                      translate([4, 0, 0]) {
                        cuboid([4.0e-2, 4.0e-2, 0.2]);
                      }
                    }
                  }
                }
              }
            }
          }
          translate([0, 0, -8]) {
            rotate([0, 0, -960]) {
              hull() {
                hull() {
                  translate([3.02, 0, 0]) {
                    cuboid([4.0e-2, 4.0e-2, 2.2]);
                  }
                  translate([4, 0, 0]) {
                    cuboid([4.0e-2, 4.0e-2, 0.2]);
                  }
                }
                translate([0, 0, 0.125]) {
                  rotate([0, 0, 15]) {
                    hull() {
                      translate([3.02, 0, 0]) {
                        cuboid([4.0e-2, 4.0e-2, 2.2]);
                      }
                      translate([4, 0, 0]) {
                        cuboid([4.0e-2, 4.0e-2, 0.2]);
                      }
                    }
                  }
                }
              }
            }
          }
          translate([0, 0, -7.875]) {
            rotate([0, 0, -945]) {
              hull() {
                hull() {
                  translate([3.02, 0, 0]) {
                    cuboid([4.0e-2, 4.0e-2, 2.2]);
                  }
                  translate([4, 0, 0]) {
                    cuboid([4.0e-2, 4.0e-2, 0.2]);
                  }
                }
                translate([0, 0, 0.125]) {
                  rotate([0, 0, 15]) {
                    hull() {
                      translate([3.02, 0, 0]) {
                        cuboid([4.0e-2, 4.0e-2, 2.2]);
                      }
                      translate([4, 0, 0]) {
                        cuboid([4.0e-2, 4.0e-2, 0.2]);
                      }
                    }
                  }
                }
              }
            }
          }
          translate([0, 0, -7.75]) {
            rotate([0, 0, -930]) {
              hull() {
                hull() {
                  translate([3.02, 0, 0]) {
                    cuboid([4.0e-2, 4.0e-2, 2.2]);
                  }
                  translate([4, 0, 0]) {
                    cuboid([4.0e-2, 4.0e-2, 0.2]);
                  }
                }
                translate([0, 0, 0.125]) {
                  rotate([0, 0, 15]) {
                    hull() {
                      translate([3.02, 0, 0]) {
                        cuboid([4.0e-2, 4.0e-2, 2.2]);
                      }
                      translate([4, 0, 0]) {
                        cuboid([4.0e-2, 4.0e-2, 0.2]);
                      }
                    }
                  }
                }
              }
            }
          }
          translate([0, 0, -7.625]) {
            rotate([0, 0, -915]) {
              hull() {
                hull() {
                  translate([3.02, 0, 0]) {
                    cuboid([4.0e-2, 4.0e-2, 2.2]);
                  }
                  translate([4, 0, 0]) {
                    cuboid([4.0e-2, 4.0e-2, 0.2]);
                  }
                }
                translate([0, 0, 0.125]) {
                  rotate([0, 0, 15]) {
                    hull() {
                      translate([3.02, 0, 0]) {
                        cuboid([4.0e-2, 4.0e-2, 2.2]);
                      }
                      translate([4, 0, 0]) {
                        cuboid([4.0e-2, 4.0e-2, 0.2]);
                      }
                    }
                  }
                }
              }
            }
          }
          translate([0, 0, -7.5]) {
            rotate([0, 0, -900]) {
              hull() {
                hull() {
                  translate([3.02, 0, 0]) {
                    cuboid([4.0e-2, 4.0e-2, 2.2]);
                  }
                  translate([4, 0, 0]) {
                    cuboid([4.0e-2, 4.0e-2, 0.2]);
                  }
                }
                translate([0, 0, 0.125]) {
                  rotate([0, 0, 15]) {
                    hull() {
                      translate([3.02, 0, 0]) {
                        cuboid([4.0e-2, 4.0e-2, 2.2]);
                      }
                      translate([4, 0, 0]) {
                        cuboid([4.0e-2, 4.0e-2, 0.2]);
                      }
                    }
                  }
                }
              }
            }
          }
          translate([0, 0, -7.375]) {
            rotate([0, 0, -885]) {
              hull() {
                hull() {
                  translate([3.02, 0, 0]) {
                    cuboid([4.0e-2, 4.0e-2, 2.2]);
                  }
                  translate([4, 0, 0]) {
                    cuboid([4.0e-2, 4.0e-2, 0.2]);
                  }
                }
                translate([0, 0, 0.125]) {
                  rotate([0, 0, 15]) {
                    hull() {
                      translate([3.02, 0, 0]) {
                        cuboid([4.0e-2, 4.0e-2, 2.2]);
                      }
                      translate([4, 0, 0]) {
                        cuboid([4.0e-2, 4.0e-2, 0.2]);
                      }
                    }
                  }
                }
              }
            }
          }
          translate([0, 0, -7.25]) {
            rotate([0, 0, -870]) {
              hull() {
                hull() {
                  translate([3.02, 0, 0]) {
                    cuboid([4.0e-2, 4.0e-2, 2.2]);
                  }
                  translate([4, 0, 0]) {
                    cuboid([4.0e-2, 4.0e-2, 0.2]);
                  }
                }
                translate([0, 0, 0.125]) {
                  rotate([0, 0, 15]) {
                    hull() {
                      translate([3.02, 0, 0]) {
                        cuboid([4.0e-2, 4.0e-2, 2.2]);
                      }
                      translate([4, 0, 0]) {
                        cuboid([4.0e-2, 4.0e-2, 0.2]);
                      }
                    }
                  }
                }
              }
            }
          }
          translate([0, 0, -7.125]) {
            rotate([0, 0, -855]) {
              hull() {
                hull() {
                  translate([3.02, 0, 0]) {
                    cuboid([4.0e-2, 4.0e-2, 2.2]);
                  }
                  translate([4, 0, 0]) {
                    cuboid([4.0e-2, 4.0e-2, 0.2]);
                  }
                }
                translate([0, 0, 0.125]) {
                  rotate([0, 0, 15]) {
                    hull() {
                      translate([3.02, 0, 0]) {
                        cuboid([4.0e-2, 4.0e-2, 2.2]);
                      }
                      translate([4, 0, 0]) {
                        cuboid([4.0e-2, 4.0e-2, 0.2]);
                      }
                    }
                  }
                }
              }
            }
          }
          translate([0, 0, -7]) {
            rotate([0, 0, -840]) {
              hull() {
                hull() {
                  translate([3.02, 0, 0]) {
                    cuboid([4.0e-2, 4.0e-2, 2.2]);
                  }
                  translate([4, 0, 0]) {
                    cuboid([4.0e-2, 4.0e-2, 0.2]);
                  }
                }
                translate([0, 0, 0.125]) {
                  rotate([0, 0, 15]) {
                    hull() {
                      translate([3.02, 0, 0]) {
                        cuboid([4.0e-2, 4.0e-2, 2.2]);
                      }
                      translate([4, 0, 0]) {
                        cuboid([4.0e-2, 4.0e-2, 0.2]);
                      }
                    }
                  }
                }
              }
            }
          }
          translate([0, 0, -6.875]) {
            rotate([0, 0, -825]) {
              hull() {
                hull() {
                  translate([3.02, 0, 0]) {
                    cuboid([4.0e-2, 4.0e-2, 2.2]);
                  }
                  translate([4, 0, 0]) {
                    cuboid([4.0e-2, 4.0e-2, 0.2]);
                  }
                }
                translate([0, 0, 0.125]) {
                  rotate([0, 0, 15]) {
                    hull() {
                      translate([3.02, 0, 0]) {
                        cuboid([4.0e-2, 4.0e-2, 2.2]);
                      }
                      translate([4, 0, 0]) {
                        cuboid([4.0e-2, 4.0e-2, 0.2]);
                      }
                    }
                  }
                }
              }
            }
          }
          translate([0, 0, -6.75]) {
            rotate([0, 0, -810]) {
              hull() {
                hull() {
                  translate([3.02, 0, 0]) {
                    cuboid([4.0e-2, 4.0e-2, 2.2]);
                  }
                  translate([4, 0, 0]) {
                    cuboid([4.0e-2, 4.0e-2, 0.2]);
                  }
                }
                translate([0, 0, 0.125]) {
                  rotate([0, 0, 15]) {
                    hull() {
                      translate([3.02, 0, 0]) {
                        cuboid([4.0e-2, 4.0e-2, 2.2]);
                      }
                      translate([4, 0, 0]) {
                        cuboid([4.0e-2, 4.0e-2, 0.2]);
                      }
                    }
                  }
                }
              }
            }
          }
          translate([0, 0, -6.625]) {
            rotate([0, 0, -795]) {
              hull() {
                hull() {
                  translate([3.02, 0, 0]) {
                    cuboid([4.0e-2, 4.0e-2, 2.2]);
                  }
                  translate([4, 0, 0]) {
                    cuboid([4.0e-2, 4.0e-2, 0.2]);
                  }
                }
                translate([0, 0, 0.125]) {
                  rotate([0, 0, 15]) {
                    hull() {
                      translate([3.02, 0, 0]) {
                        cuboid([4.0e-2, 4.0e-2, 2.2]);
                      }
                      translate([4, 0, 0]) {
                        cuboid([4.0e-2, 4.0e-2, 0.2]);
                      }
                    }
                  }
                }
              }
            }
          }
          translate([0, 0, -6.5]) {
            rotate([0, 0, -780]) {
              hull() {
                hull() {
                  translate([3.02, 0, 0]) {
                    cuboid([4.0e-2, 4.0e-2, 2.2]);
                  }
                  translate([4, 0, 0]) {
                    cuboid([4.0e-2, 4.0e-2, 0.2]);
                  }
                }
                translate([0, 0, 0.125]) {
                  rotate([0, 0, 15]) {
                    hull() {
                      translate([3.02, 0, 0]) {
                        cuboid([4.0e-2, 4.0e-2, 2.2]);
                      }
                      translate([4, 0, 0]) {
                        cuboid([4.0e-2, 4.0e-2, 0.2]);
                      }
                    }
                  }
                }
              }
            }
          }
          translate([0, 0, -6.375]) {
            rotate([0, 0, -765]) {
              hull() {
                hull() {
                  translate([3.02, 0, 0]) {
                    cuboid([4.0e-2, 4.0e-2, 2.2]);
                  }
                  translate([4, 0, 0]) {
                    cuboid([4.0e-2, 4.0e-2, 0.2]);
                  }
                }
                translate([0, 0, 0.125]) {
                  rotate([0, 0, 15]) {
                    hull() {
                      translate([3.02, 0, 0]) {
                        cuboid([4.0e-2, 4.0e-2, 2.2]);
                      }
                      translate([4, 0, 0]) {
                        cuboid([4.0e-2, 4.0e-2, 0.2]);
                      }
                    }
                  }
                }
              }
            }
          }
          translate([0, 0, -6.25]) {
            rotate([0, 0, -750]) {
              hull() {
                hull() {
                  translate([3.02, 0, 0]) {
                    cuboid([4.0e-2, 4.0e-2, 2.2]);
                  }
                  translate([4, 0, 0]) {
                    cuboid([4.0e-2, 4.0e-2, 0.2]);
                  }
                }
                translate([0, 0, 0.125]) {
                  rotate([0, 0, 15]) {
                    hull() {
                      translate([3.02, 0, 0]) {
                        cuboid([4.0e-2, 4.0e-2, 2.2]);
                      }
                      translate([4, 0, 0]) {
                        cuboid([4.0e-2, 4.0e-2, 0.2]);
                      }
                    }
                  }
                }
              }
            }
          }
          translate([0, 0, -6.125]) {
            rotate([0, 0, -735]) {
              hull() {
                hull() {
                  translate([3.02, 0, 0]) {
                    cuboid([4.0e-2, 4.0e-2, 2.2]);
                  }
                  translate([4, 0, 0]) {
                    cuboid([4.0e-2, 4.0e-2, 0.2]);
                  }
                }
                translate([0, 0, 0.125]) {
                  rotate([0, 0, 15]) {
                    hull() {
                      translate([3.02, 0, 0]) {
                        cuboid([4.0e-2, 4.0e-2, 2.2]);
                      }
                      translate([4, 0, 0]) {
                        cuboid([4.0e-2, 4.0e-2, 0.2]);
                      }
                    }
                  }
                }
              }
            }
          }
          translate([0, 0, -6]) {
            rotate([0, 0, -720]) {
              hull() {
                hull() {
                  translate([3.02, 0, 0]) {
                    cuboid([4.0e-2, 4.0e-2, 2.2]);
                  }
                  translate([4, 0, 0]) {
                    cuboid([4.0e-2, 4.0e-2, 0.2]);
                  }
                }
                translate([0, 0, 0.125]) {
                  rotate([0, 0, 15]) {
                    hull() {
                      translate([3.02, 0, 0]) {
                        cuboid([4.0e-2, 4.0e-2, 2.2]);
                      }
                      translate([4, 0, 0]) {
                        cuboid([4.0e-2, 4.0e-2, 0.2]);
                      }
                    }
                  }
                }
              }
            }
          }
          translate([0, 0, -5.875]) {
            rotate([0, 0, -705]) {
              hull() {
                hull() {
                  translate([3.02, 0, 0]) {
                    cuboid([4.0e-2, 4.0e-2, 2.2]);
                  }
                  translate([4, 0, 0]) {
                    cuboid([4.0e-2, 4.0e-2, 0.2]);
                  }
                }
                translate([0, 0, 0.125]) {
                  rotate([0, 0, 15]) {
                    hull() {
                      translate([3.02, 0, 0]) {
                        cuboid([4.0e-2, 4.0e-2, 2.2]);
                      }
                      translate([4, 0, 0]) {
                        cuboid([4.0e-2, 4.0e-2, 0.2]);
                      }
                    }
                  }
                }
              }
            }
          }
          translate([0, 0, -5.75]) {
            rotate([0, 0, -690]) {
              hull() {
                hull() {
                  translate([3.02, 0, 0]) {
                    cuboid([4.0e-2, 4.0e-2, 2.2]);
                  }
                  translate([4, 0, 0]) {
                    cuboid([4.0e-2, 4.0e-2, 0.2]);
                  }
                }
                translate([0, 0, 0.125]) {
                  rotate([0, 0, 15]) {
                    hull() {
                      translate([3.02, 0, 0]) {
                        cuboid([4.0e-2, 4.0e-2, 2.2]);
                      }
                      translate([4, 0, 0]) {
                        cuboid([4.0e-2, 4.0e-2, 0.2]);
                      }
                    }
                  }
                }
              }
            }
          }
          translate([0, 0, -5.625]) {
            rotate([0, 0, -675]) {
              hull() {
                hull() {
                  translate([3.02, 0, 0]) {
                    cuboid([4.0e-2, 4.0e-2, 2.2]);
                  }
                  translate([4, 0, 0]) {
                    cuboid([4.0e-2, 4.0e-2, 0.2]);
                  }
                }
                translate([0, 0, 0.125]) {
                  rotate([0, 0, 15]) {
                    hull() {
                      translate([3.02, 0, 0]) {
                        cuboid([4.0e-2, 4.0e-2, 2.2]);
                      }
                      translate([4, 0, 0]) {
                        cuboid([4.0e-2, 4.0e-2, 0.2]);
                      }
                    }
                  }
                }
              }
            }
          }
          translate([0, 0, -5.5]) {
            rotate([0, 0, -660]) {
              hull() {
                hull() {
                  translate([3.02, 0, 0]) {
                    cuboid([4.0e-2, 4.0e-2, 2.2]);
                  }
                  translate([4, 0, 0]) {
                    cuboid([4.0e-2, 4.0e-2, 0.2]);
                  }
                }
                translate([0, 0, 0.125]) {
                  rotate([0, 0, 15]) {
                    hull() {
                      translate([3.02, 0, 0]) {
                        cuboid([4.0e-2, 4.0e-2, 2.2]);
                      }
                      translate([4, 0, 0]) {
                        cuboid([4.0e-2, 4.0e-2, 0.2]);
                      }
                    }
                  }
                }
              }
            }
          }
          translate([0, 0, -5.375]) {
            rotate([0, 0, -645]) {
              hull() {
                hull() {
                  translate([3.02, 0, 0]) {
                    cuboid([4.0e-2, 4.0e-2, 2.2]);
                  }
                  translate([4, 0, 0]) {
                    cuboid([4.0e-2, 4.0e-2, 0.2]);
                  }
                }
                translate([0, 0, 0.125]) {
                  rotate([0, 0, 15]) {
                    hull() {
                      translate([3.02, 0, 0]) {
                        cuboid([4.0e-2, 4.0e-2, 2.2]);
                      }
                      translate([4, 0, 0]) {
                        cuboid([4.0e-2, 4.0e-2, 0.2]);
                      }
                    }
                  }
                }
              }
            }
          }
          translate([0, 0, -5.25]) {
            rotate([0, 0, -630]) {
              hull() {
                hull() {
                  translate([3.02, 0, 0]) {
                    cuboid([4.0e-2, 4.0e-2, 2.2]);
                  }
                  translate([4, 0, 0]) {
                    cuboid([4.0e-2, 4.0e-2, 0.2]);
                  }
                }
                translate([0, 0, 0.125]) {
                  rotate([0, 0, 15]) {
                    hull() {
                      translate([3.02, 0, 0]) {
                        cuboid([4.0e-2, 4.0e-2, 2.2]);
                      }
                      translate([4, 0, 0]) {
                        cuboid([4.0e-2, 4.0e-2, 0.2]);
                      }
                    }
                  }
                }
              }
            }
          }
          translate([0, 0, -5.125]) {
            rotate([0, 0, -615]) {
              hull() {
                hull() {
                  translate([3.02, 0, 0]) {
                    cuboid([4.0e-2, 4.0e-2, 2.2]);
                  }
                  translate([4, 0, 0]) {
                    cuboid([4.0e-2, 4.0e-2, 0.2]);
                  }
                }
                translate([0, 0, 0.125]) {
                  rotate([0, 0, 15]) {
                    hull() {
                      translate([3.02, 0, 0]) {
                        cuboid([4.0e-2, 4.0e-2, 2.2]);
                      }
                      translate([4, 0, 0]) {
                        cuboid([4.0e-2, 4.0e-2, 0.2]);
                      }
                    }
                  }
                }
              }
            }
          }
          translate([0, 0, -5]) {
            rotate([0, 0, -600]) {
              hull() {
                hull() {
                  translate([3.02, 0, 0]) {
                    cuboid([4.0e-2, 4.0e-2, 2.2]);
                  }
                  translate([4, 0, 0]) {
                    cuboid([4.0e-2, 4.0e-2, 0.2]);
                  }
                }
                translate([0, 0, 0.125]) {
                  rotate([0, 0, 15]) {
                    hull() {
                      translate([3.02, 0, 0]) {
                        cuboid([4.0e-2, 4.0e-2, 2.2]);
                      }
                      translate([4, 0, 0]) {
                        cuboid([4.0e-2, 4.0e-2, 0.2]);
                      }
                    }
                  }
                }
              }
            }
          }
          translate([0, 0, -4.875]) {
            rotate([0, 0, -585]) {
              hull() {
                hull() {
                  translate([3.02, 0, 0]) {
                    cuboid([4.0e-2, 4.0e-2, 2.2]);
                  }
                  translate([4, 0, 0]) {
                    cuboid([4.0e-2, 4.0e-2, 0.2]);
                  }
                }
                translate([0, 0, 0.125]) {
                  rotate([0, 0, 15]) {
                    hull() {
                      translate([3.02, 0, 0]) {
                        cuboid([4.0e-2, 4.0e-2, 2.2]);
                      }
                      translate([4, 0, 0]) {
                        cuboid([4.0e-2, 4.0e-2, 0.2]);
                      }
                    }
                  }
                }
              }
            }
          }
          translate([0, 0, -4.75]) {
            rotate([0, 0, -570]) {
              hull() {
                hull() {
                  translate([3.02, 0, 0]) {
                    cuboid([4.0e-2, 4.0e-2, 2.2]);
                  }
                  translate([4, 0, 0]) {
                    cuboid([4.0e-2, 4.0e-2, 0.2]);
                  }
                }
                translate([0, 0, 0.125]) {
                  rotate([0, 0, 15]) {
                    hull() {
                      translate([3.02, 0, 0]) {
                        cuboid([4.0e-2, 4.0e-2, 2.2]);
                      }
                      translate([4, 0, 0]) {
                        cuboid([4.0e-2, 4.0e-2, 0.2]);
                      }
                    }
                  }
                }
              }
            }
          }
          translate([0, 0, -4.625]) {
            rotate([0, 0, -555]) {
              hull() {
                hull() {
                  translate([3.02, 0, 0]) {
                    cuboid([4.0e-2, 4.0e-2, 2.2]);
                  }
                  translate([4, 0, 0]) {
                    cuboid([4.0e-2, 4.0e-2, 0.2]);
                  }
                }
                translate([0, 0, 0.125]) {
                  rotate([0, 0, 15]) {
                    hull() {
                      translate([3.02, 0, 0]) {
                        cuboid([4.0e-2, 4.0e-2, 2.2]);
                      }
                      translate([4, 0, 0]) {
                        cuboid([4.0e-2, 4.0e-2, 0.2]);
                      }
                    }
                  }
                }
              }
            }
          }
          translate([0, 0, -4.5]) {
            rotate([0, 0, -540]) {
              hull() {
                hull() {
                  translate([3.02, 0, 0]) {
                    cuboid([4.0e-2, 4.0e-2, 2.2]);
                  }
                  translate([4, 0, 0]) {
                    cuboid([4.0e-2, 4.0e-2, 0.2]);
                  }
                }
                translate([0, 0, 0.125]) {
                  rotate([0, 0, 15]) {
                    hull() {
                      translate([3.02, 0, 0]) {
                        cuboid([4.0e-2, 4.0e-2, 2.2]);
                      }
                      translate([4, 0, 0]) {
                        cuboid([4.0e-2, 4.0e-2, 0.2]);
                      }
                    }
                  }
                }
              }
            }
          }
          translate([0, 0, -4.375]) {
            rotate([0, 0, -525]) {
              hull() {
                hull() {
                  translate([3.02, 0, 0]) {
                    cuboid([4.0e-2, 4.0e-2, 2.2]);
                  }
                  translate([4, 0, 0]) {
                    cuboid([4.0e-2, 4.0e-2, 0.2]);
                  }
                }
                translate([0, 0, 0.125]) {
                  rotate([0, 0, 15]) {
                    hull() {
                      translate([3.02, 0, 0]) {
                        cuboid([4.0e-2, 4.0e-2, 2.2]);
                      }
                      translate([4, 0, 0]) {
                        cuboid([4.0e-2, 4.0e-2, 0.2]);
                      }
                    }
                  }
                }
              }
            }
          }
          translate([0, 0, -4.25]) {
            rotate([0, 0, -510]) {
              hull() {
                hull() {
                  translate([3.02, 0, 0]) {
                    cuboid([4.0e-2, 4.0e-2, 2.2]);
                  }
                  translate([4, 0, 0]) {
                    cuboid([4.0e-2, 4.0e-2, 0.2]);
                  }
                }
                translate([0, 0, 0.125]) {
                  rotate([0, 0, 15]) {
                    hull() {
                      translate([3.02, 0, 0]) {
                        cuboid([4.0e-2, 4.0e-2, 2.2]);
                      }
                      translate([4, 0, 0]) {
                        cuboid([4.0e-2, 4.0e-2, 0.2]);
                      }
                    }
                  }
                }
              }
            }
          }
          translate([0, 0, -4.125]) {
            rotate([0, 0, -495]) {
              hull() {
                hull() {
                  translate([3.02, 0, 0]) {
                    cuboid([4.0e-2, 4.0e-2, 2.2]);
                  }
                  translate([4, 0, 0]) {
                    cuboid([4.0e-2, 4.0e-2, 0.2]);
                  }
                }
                translate([0, 0, 0.125]) {
                  rotate([0, 0, 15]) {
                    hull() {
                      translate([3.02, 0, 0]) {
                        cuboid([4.0e-2, 4.0e-2, 2.2]);
                      }
                      translate([4, 0, 0]) {
                        cuboid([4.0e-2, 4.0e-2, 0.2]);
                      }
                    }
                  }
                }
              }
            }
          }
          translate([0, 0, -4]) {
            rotate([0, 0, -480]) {
              hull() {
                hull() {
                  translate([3.02, 0, 0]) {
                    cuboid([4.0e-2, 4.0e-2, 2.2]);
                  }
                  translate([4, 0, 0]) {
                    cuboid([4.0e-2, 4.0e-2, 0.2]);
                  }
                }
                translate([0, 0, 0.125]) {
                  rotate([0, 0, 15]) {
                    hull() {
                      translate([3.02, 0, 0]) {
                        cuboid([4.0e-2, 4.0e-2, 2.2]);
                      }
                      translate([4, 0, 0]) {
                        cuboid([4.0e-2, 4.0e-2, 0.2]);
                      }
                    }
                  }
                }
              }
            }
          }
          translate([0, 0, -3.875]) {
            rotate([0, 0, -465]) {
              hull() {
                hull() {
                  translate([3.02, 0, 0]) {
                    cuboid([4.0e-2, 4.0e-2, 2.2]);
                  }
                  translate([4, 0, 0]) {
                    cuboid([4.0e-2, 4.0e-2, 0.2]);
                  }
                }
                translate([0, 0, 0.125]) {
                  rotate([0, 0, 15]) {
                    hull() {
                      translate([3.02, 0, 0]) {
                        cuboid([4.0e-2, 4.0e-2, 2.2]);
                      }
                      translate([4, 0, 0]) {
                        cuboid([4.0e-2, 4.0e-2, 0.2]);
                      }
                    }
                  }
                }
              }
            }
          }
          translate([0, 0, -3.75]) {
            rotate([0, 0, -450]) {
              hull() {
                hull() {
                  translate([3.02, 0, 0]) {
                    cuboid([4.0e-2, 4.0e-2, 2.2]);
                  }
                  translate([4, 0, 0]) {
                    cuboid([4.0e-2, 4.0e-2, 0.2]);
                  }
                }
                translate([0, 0, 0.125]) {
                  rotate([0, 0, 15]) {
                    hull() {
                      translate([3.02, 0, 0]) {
                        cuboid([4.0e-2, 4.0e-2, 2.2]);
                      }
                      translate([4, 0, 0]) {
                        cuboid([4.0e-2, 4.0e-2, 0.2]);
                      }
                    }
                  }
                }
              }
            }
          }
          translate([0, 0, -3.625]) {
            rotate([0, 0, -435]) {
              hull() {
                hull() {
                  translate([3.02, 0, 0]) {
                    cuboid([4.0e-2, 4.0e-2, 2.2]);
                  }
                  translate([4, 0, 0]) {
                    cuboid([4.0e-2, 4.0e-2, 0.2]);
                  }
                }
                translate([0, 0, 0.125]) {
                  rotate([0, 0, 15]) {
                    hull() {
                      translate([3.02, 0, 0]) {
                        cuboid([4.0e-2, 4.0e-2, 2.2]);
                      }
                      translate([4, 0, 0]) {
                        cuboid([4.0e-2, 4.0e-2, 0.2]);
                      }
                    }
                  }
                }
              }
            }
          }
          translate([0, 0, -3.5]) {
            rotate([0, 0, -420]) {
              hull() {
                hull() {
                  translate([3.02, 0, 0]) {
                    cuboid([4.0e-2, 4.0e-2, 2.2]);
                  }
                  translate([4, 0, 0]) {
                    cuboid([4.0e-2, 4.0e-2, 0.2]);
                  }
                }
                translate([0, 0, 0.125]) {
                  rotate([0, 0, 15]) {
                    hull() {
                      translate([3.02, 0, 0]) {
                        cuboid([4.0e-2, 4.0e-2, 2.2]);
                      }
                      translate([4, 0, 0]) {
                        cuboid([4.0e-2, 4.0e-2, 0.2]);
                      }
                    }
                  }
                }
              }
            }
          }
          translate([0, 0, -3.375]) {
            rotate([0, 0, -405]) {
              hull() {
                hull() {
                  translate([3.02, 0, 0]) {
                    cuboid([4.0e-2, 4.0e-2, 2.2]);
                  }
                  translate([4, 0, 0]) {
                    cuboid([4.0e-2, 4.0e-2, 0.2]);
                  }
                }
                translate([0, 0, 0.125]) {
                  rotate([0, 0, 15]) {
                    hull() {
                      translate([3.02, 0, 0]) {
                        cuboid([4.0e-2, 4.0e-2, 2.2]);
                      }
                      translate([4, 0, 0]) {
                        cuboid([4.0e-2, 4.0e-2, 0.2]);
                      }
                    }
                  }
                }
              }
            }
          }
          translate([0, 0, -3.25]) {
            rotate([0, 0, -390]) {
              hull() {
                hull() {
                  translate([3.02, 0, 0]) {
                    cuboid([4.0e-2, 4.0e-2, 2.2]);
                  }
                  translate([4, 0, 0]) {
                    cuboid([4.0e-2, 4.0e-2, 0.2]);
                  }
                }
                translate([0, 0, 0.125]) {
                  rotate([0, 0, 15]) {
                    hull() {
                      translate([3.02, 0, 0]) {
                        cuboid([4.0e-2, 4.0e-2, 2.2]);
                      }
                      translate([4, 0, 0]) {
                        cuboid([4.0e-2, 4.0e-2, 0.2]);
                      }
                    }
                  }
                }
              }
            }
          }
          translate([0, 0, -3.125]) {
            rotate([0, 0, -375]) {
              hull() {
                hull() {
                  translate([3.02, 0, 0]) {
                    cuboid([4.0e-2, 4.0e-2, 2.2]);
                  }
                  translate([4, 0, 0]) {
                    cuboid([4.0e-2, 4.0e-2, 0.2]);
                  }
                }
                translate([0, 0, 0.125]) {
                  rotate([0, 0, 15]) {
                    hull() {
                      translate([3.02, 0, 0]) {
                        cuboid([4.0e-2, 4.0e-2, 2.2]);
                      }
                      translate([4, 0, 0]) {
                        cuboid([4.0e-2, 4.0e-2, 0.2]);
                      }
                    }
                  }
                }
              }
            }
          }
          translate([0, 0, -3]) {
            rotate([0, 0, -360]) {
              hull() {
                hull() {
                  translate([3.02, 0, 0]) {
                    cuboid([4.0e-2, 4.0e-2, 2.2]);
                  }
                  translate([4, 0, 0]) {
                    cuboid([4.0e-2, 4.0e-2, 0.2]);
                  }
                }
                translate([0, 0, 0.125]) {
                  rotate([0, 0, 15]) {
                    hull() {
                      translate([3.02, 0, 0]) {
                        cuboid([4.0e-2, 4.0e-2, 2.2]);
                      }
                      translate([4, 0, 0]) {
                        cuboid([4.0e-2, 4.0e-2, 0.2]);
                      }
                    }
                  }
                }
              }
            }
          }
          translate([0, 0, -2.875]) {
            rotate([0, 0, -345]) {
              hull() {
                hull() {
                  translate([3.02, 0, 0]) {
                    cuboid([4.0e-2, 4.0e-2, 2.2]);
                  }
                  translate([4, 0, 0]) {
                    cuboid([4.0e-2, 4.0e-2, 0.2]);
                  }
                }
                translate([0, 0, 0.125]) {
                  rotate([0, 0, 15]) {
                    hull() {
                      translate([3.02, 0, 0]) {
                        cuboid([4.0e-2, 4.0e-2, 2.2]);
                      }
                      translate([4, 0, 0]) {
                        cuboid([4.0e-2, 4.0e-2, 0.2]);
                      }
                    }
                  }
                }
              }
            }
          }
          translate([0, 0, -2.75]) {
            rotate([0, 0, -330]) {
              hull() {
                hull() {
                  translate([3.02, 0, 0]) {
                    cuboid([4.0e-2, 4.0e-2, 2.2]);
                  }
                  translate([4, 0, 0]) {
                    cuboid([4.0e-2, 4.0e-2, 0.2]);
                  }
                }
                translate([0, 0, 0.125]) {
                  rotate([0, 0, 15]) {
                    hull() {
                      translate([3.02, 0, 0]) {
                        cuboid([4.0e-2, 4.0e-2, 2.2]);
                      }
                      translate([4, 0, 0]) {
                        cuboid([4.0e-2, 4.0e-2, 0.2]);
                      }
                    }
                  }
                }
              }
            }
          }
          translate([0, 0, -2.625]) {
            rotate([0, 0, -315]) {
              hull() {
                hull() {
                  translate([3.02, 0, 0]) {
                    cuboid([4.0e-2, 4.0e-2, 2.2]);
                  }
                  translate([4, 0, 0]) {
                    cuboid([4.0e-2, 4.0e-2, 0.2]);
                  }
                }
                translate([0, 0, 0.125]) {
                  rotate([0, 0, 15]) {
                    hull() {
                      translate([3.02, 0, 0]) {
                        cuboid([4.0e-2, 4.0e-2, 2.2]);
                      }
                      translate([4, 0, 0]) {
                        cuboid([4.0e-2, 4.0e-2, 0.2]);
                      }
                    }
                  }
                }
              }
            }
          }
          translate([0, 0, -2.5]) {
            rotate([0, 0, -300]) {
              hull() {
                hull() {
                  translate([3.02, 0, 0]) {
                    cuboid([4.0e-2, 4.0e-2, 2.2]);
                  }
                  translate([4, 0, 0]) {
                    cuboid([4.0e-2, 4.0e-2, 0.2]);
                  }
                }
                translate([0, 0, 0.125]) {
                  rotate([0, 0, 15]) {
                    hull() {
                      translate([3.02, 0, 0]) {
                        cuboid([4.0e-2, 4.0e-2, 2.2]);
                      }
                      translate([4, 0, 0]) {
                        cuboid([4.0e-2, 4.0e-2, 0.2]);
                      }
                    }
                  }
                }
              }
            }
          }
          translate([0, 0, -2.375]) {
            rotate([0, 0, -285]) {
              hull() {
                hull() {
                  translate([3.02, 0, 0]) {
                    cuboid([4.0e-2, 4.0e-2, 2.2]);
                  }
                  translate([4, 0, 0]) {
                    cuboid([4.0e-2, 4.0e-2, 0.2]);
                  }
                }
                translate([0, 0, 0.125]) {
                  rotate([0, 0, 15]) {
                    hull() {
                      translate([3.02, 0, 0]) {
                        cuboid([4.0e-2, 4.0e-2, 2.2]);
                      }
                      translate([4, 0, 0]) {
                        cuboid([4.0e-2, 4.0e-2, 0.2]);
                      }
                    }
                  }
                }
              }
            }
          }
          translate([0, 0, -2.25]) {
            rotate([0, 0, -270]) {
              hull() {
                hull() {
                  translate([3.02, 0, 0]) {
                    cuboid([4.0e-2, 4.0e-2, 2.2]);
                  }
                  translate([4, 0, 0]) {
                    cuboid([4.0e-2, 4.0e-2, 0.2]);
                  }
                }
                translate([0, 0, 0.125]) {
                  rotate([0, 0, 15]) {
                    hull() {
                      translate([3.02, 0, 0]) {
                        cuboid([4.0e-2, 4.0e-2, 2.2]);
                      }
                      translate([4, 0, 0]) {
                        cuboid([4.0e-2, 4.0e-2, 0.2]);
                      }
                    }
                  }
                }
              }
            }
          }
          translate([0, 0, -2.125]) {
            rotate([0, 0, -255]) {
              hull() {
                hull() {
                  translate([3.02, 0, 0]) {
                    cuboid([4.0e-2, 4.0e-2, 2.2]);
                  }
                  translate([4, 0, 0]) {
                    cuboid([4.0e-2, 4.0e-2, 0.2]);
                  }
                }
                translate([0, 0, 0.125]) {
                  rotate([0, 0, 15]) {
                    hull() {
                      translate([3.02, 0, 0]) {
                        cuboid([4.0e-2, 4.0e-2, 2.2]);
                      }
                      translate([4, 0, 0]) {
                        cuboid([4.0e-2, 4.0e-2, 0.2]);
                      }
                    }
                  }
                }
              }
            }
          }
          translate([0, 0, -2]) {
            rotate([0, 0, -240]) {
              hull() {
                hull() {
                  translate([3.02, 0, 0]) {
                    cuboid([4.0e-2, 4.0e-2, 2.2]);
                  }
                  translate([4, 0, 0]) {
                    cuboid([4.0e-2, 4.0e-2, 0.2]);
                  }
                }
                translate([0, 0, 0.125]) {
                  rotate([0, 0, 15]) {
                    hull() {
                      translate([3.02, 0, 0]) {
                        cuboid([4.0e-2, 4.0e-2, 2.2]);
                      }
                      translate([4, 0, 0]) {
                        cuboid([4.0e-2, 4.0e-2, 0.2]);
                      }
                    }
                  }
                }
              }
            }
          }
          translate([0, 0, -1.875]) {
            rotate([0, 0, -225]) {
              hull() {
                hull() {
                  translate([3.02, 0, 0]) {
                    cuboid([4.0e-2, 4.0e-2, 2.2]);
                  }
                  translate([4, 0, 0]) {
                    cuboid([4.0e-2, 4.0e-2, 0.2]);
                  }
                }
                translate([0, 0, 0.125]) {
                  rotate([0, 0, 15]) {
                    hull() {
                      translate([3.02, 0, 0]) {
                        cuboid([4.0e-2, 4.0e-2, 2.2]);
                      }
                      translate([4, 0, 0]) {
                        cuboid([4.0e-2, 4.0e-2, 0.2]);
                      }
                    }
                  }
                }
              }
            }
          }
          translate([0, 0, -1.75]) {
            rotate([0, 0, -210]) {
              hull() {
                hull() {
                  translate([3.02, 0, 0]) {
                    cuboid([4.0e-2, 4.0e-2, 2.2]);
                  }
                  translate([4, 0, 0]) {
                    cuboid([4.0e-2, 4.0e-2, 0.2]);
                  }
                }
                translate([0, 0, 0.125]) {
                  rotate([0, 0, 15]) {
                    hull() {
                      translate([3.02, 0, 0]) {
                        cuboid([4.0e-2, 4.0e-2, 2.2]);
                      }
                      translate([4, 0, 0]) {
                        cuboid([4.0e-2, 4.0e-2, 0.2]);
                      }
                    }
                  }
                }
              }
            }
          }
          translate([0, 0, -1.625]) {
            rotate([0, 0, -195]) {
              hull() {
                hull() {
                  translate([3.02, 0, 0]) {
                    cuboid([4.0e-2, 4.0e-2, 2.2]);
                  }
                  translate([4, 0, 0]) {
                    cuboid([4.0e-2, 4.0e-2, 0.2]);
                  }
                }
                translate([0, 0, 0.125]) {
                  rotate([0, 0, 15]) {
                    hull() {
                      translate([3.02, 0, 0]) {
                        cuboid([4.0e-2, 4.0e-2, 2.2]);
                      }
                      translate([4, 0, 0]) {
                        cuboid([4.0e-2, 4.0e-2, 0.2]);
                      }
                    }
                  }
                }
              }
            }
          }
          translate([0, 0, -1.5]) {
            rotate([0, 0, -180]) {
              hull() {
                hull() {
                  translate([3.02, 0, 0]) {
                    cuboid([4.0e-2, 4.0e-2, 2.2]);
                  }
                  translate([4, 0, 0]) {
                    cuboid([4.0e-2, 4.0e-2, 0.2]);
                  }
                }
                translate([0, 0, 0.125]) {
                  rotate([0, 0, 15]) {
                    hull() {
                      translate([3.02, 0, 0]) {
                        cuboid([4.0e-2, 4.0e-2, 2.2]);
                      }
                      translate([4, 0, 0]) {
                        cuboid([4.0e-2, 4.0e-2, 0.2]);
                      }
                    }
                  }
                }
              }
            }
          }
          translate([0, 0, -1.375]) {
            rotate([0, 0, -165]) {
              hull() {
                hull() {
                  translate([3.02, 0, 0]) {
                    cuboid([4.0e-2, 4.0e-2, 2.2]);
                  }
                  translate([4, 0, 0]) {
                    cuboid([4.0e-2, 4.0e-2, 0.2]);
                  }
                }
                translate([0, 0, 0.125]) {
                  rotate([0, 0, 15]) {
                    hull() {
                      translate([3.02, 0, 0]) {
                        cuboid([4.0e-2, 4.0e-2, 2.2]);
                      }
                      translate([4, 0, 0]) {
                        cuboid([4.0e-2, 4.0e-2, 0.2]);
                      }
                    }
                  }
                }
              }
            }
          }
          translate([0, 0, -1.25]) {
            rotate([0, 0, -150]) {
              hull() {
                hull() {
                  translate([3.02, 0, 0]) {
                    cuboid([4.0e-2, 4.0e-2, 2.2]);
                  }
                  translate([4, 0, 0]) {
                    cuboid([4.0e-2, 4.0e-2, 0.2]);
                  }
                }
                translate([0, 0, 0.125]) {
                  rotate([0, 0, 15]) {
                    hull() {
                      translate([3.02, 0, 0]) {
                        cuboid([4.0e-2, 4.0e-2, 2.2]);
                      }
                      translate([4, 0, 0]) {
                        cuboid([4.0e-2, 4.0e-2, 0.2]);
                      }
                    }
                  }
                }
              }
            }
          }
          translate([0, 0, -1.125]) {
            rotate([0, 0, -135]) {
              hull() {
                hull() {
                  translate([3.02, 0, 0]) {
                    cuboid([4.0e-2, 4.0e-2, 2.2]);
                  }
                  translate([4, 0, 0]) {
                    cuboid([4.0e-2, 4.0e-2, 0.2]);
                  }
                }
                translate([0, 0, 0.125]) {
                  rotate([0, 0, 15]) {
                    hull() {
                      translate([3.02, 0, 0]) {
                        cuboid([4.0e-2, 4.0e-2, 2.2]);
                      }
                      translate([4, 0, 0]) {
                        cuboid([4.0e-2, 4.0e-2, 0.2]);
                      }
                    }
                  }
                }
              }
            }
          }
          translate([0, 0, -1]) {
            rotate([0, 0, -120]) {
              hull() {
                hull() {
                  translate([3.02, 0, 0]) {
                    cuboid([4.0e-2, 4.0e-2, 2.2]);
                  }
                  translate([4, 0, 0]) {
                    cuboid([4.0e-2, 4.0e-2, 0.2]);
                  }
                }
                translate([0, 0, 0.125]) {
                  rotate([0, 0, 15]) {
                    hull() {
                      translate([3.02, 0, 0]) {
                        cuboid([4.0e-2, 4.0e-2, 2.2]);
                      }
                      translate([4, 0, 0]) {
                        cuboid([4.0e-2, 4.0e-2, 0.2]);
                      }
                    }
                  }
                }
              }
            }
          }
          translate([0, 0, -0.875]) {
            rotate([0, 0, -105]) {
              hull() {
                hull() {
                  translate([3.02, 0, 0]) {
                    cuboid([4.0e-2, 4.0e-2, 2.2]);
                  }
                  translate([4, 0, 0]) {
                    cuboid([4.0e-2, 4.0e-2, 0.2]);
                  }
                }
                translate([0, 0, 0.125]) {
                  rotate([0, 0, 15]) {
                    hull() {
                      translate([3.02, 0, 0]) {
                        cuboid([4.0e-2, 4.0e-2, 2.2]);
                      }
                      translate([4, 0, 0]) {
                        cuboid([4.0e-2, 4.0e-2, 0.2]);
                      }
                    }
                  }
                }
              }
            }
          }
          translate([0, 0, -0.75]) {
            rotate([0, 0, -90]) {
              hull() {
                hull() {
                  translate([3.02, 0, 0]) {
                    cuboid([4.0e-2, 4.0e-2, 2.2]);
                  }
                  translate([4, 0, 0]) {
                    cuboid([4.0e-2, 4.0e-2, 0.2]);
                  }
                }
                translate([0, 0, 0.125]) {
                  rotate([0, 0, 15]) {
                    hull() {
                      translate([3.02, 0, 0]) {
                        cuboid([4.0e-2, 4.0e-2, 2.2]);
                      }
                      translate([4, 0, 0]) {
                        cuboid([4.0e-2, 4.0e-2, 0.2]);
                      }
                    }
                  }
                }
              }
            }
          }
          translate([0, 0, -0.625]) {
            rotate([0, 0, -75]) {
              hull() {
                hull() {
                  translate([3.02, 0, 0]) {
                    cuboid([4.0e-2, 4.0e-2, 2.2]);
                  }
                  translate([4, 0, 0]) {
                    cuboid([4.0e-2, 4.0e-2, 0.2]);
                  }
                }
                translate([0, 0, 0.125]) {
                  rotate([0, 0, 15]) {
                    hull() {
                      translate([3.02, 0, 0]) {
                        cuboid([4.0e-2, 4.0e-2, 2.2]);
                      }
                      translate([4, 0, 0]) {
                        cuboid([4.0e-2, 4.0e-2, 0.2]);
                      }
                    }
                  }
                }
              }
            }
          }
          translate([0, 0, -0.5]) {
            rotate([0, 0, -60]) {
              hull() {
                hull() {
                  translate([3.02, 0, 0]) {
                    cuboid([4.0e-2, 4.0e-2, 2.2]);
                  }
                  translate([4, 0, 0]) {
                    cuboid([4.0e-2, 4.0e-2, 0.2]);
                  }
                }
                translate([0, 0, 0.125]) {
                  rotate([0, 0, 15]) {
                    hull() {
                      translate([3.02, 0, 0]) {
                        cuboid([4.0e-2, 4.0e-2, 2.2]);
                      }
                      translate([4, 0, 0]) {
                        cuboid([4.0e-2, 4.0e-2, 0.2]);
                      }
                    }
                  }
                }
              }
            }
          }
          translate([0, 0, -0.375]) {
            rotate([0, 0, -45]) {
              hull() {
                hull() {
                  translate([3.02, 0, 0]) {
                    cuboid([4.0e-2, 4.0e-2, 2.2]);
                  }
                  translate([4, 0, 0]) {
                    cuboid([4.0e-2, 4.0e-2, 0.2]);
                  }
                }
                translate([0, 0, 0.125]) {
                  rotate([0, 0, 15]) {
                    hull() {
                      translate([3.02, 0, 0]) {
                        cuboid([4.0e-2, 4.0e-2, 2.2]);
                      }
                      translate([4, 0, 0]) {
                        cuboid([4.0e-2, 4.0e-2, 0.2]);
                      }
                    }
                  }
                }
              }
            }
          }
          translate([0, 0, -0.25]) {
            rotate([0, 0, -30]) {
              hull() {
                hull() {
                  translate([3.02, 0, 0]) {
                    cuboid([4.0e-2, 4.0e-2, 2.2]);
                  }
                  translate([4, 0, 0]) {
                    cuboid([4.0e-2, 4.0e-2, 0.2]);
                  }
                }
                translate([0, 0, 0.125]) {
                  rotate([0, 0, 15]) {
                    hull() {
                      translate([3.02, 0, 0]) {
                        cuboid([4.0e-2, 4.0e-2, 2.2]);
                      }
                      translate([4, 0, 0]) {
                        cuboid([4.0e-2, 4.0e-2, 0.2]);
                      }
                    }
                  }
                }
              }
            }
          }
          translate([0, 0, -0.125]) {
            rotate([0, 0, -15]) {
              hull() {
                hull() {
                  translate([3.02, 0, 0]) {
                    cuboid([4.0e-2, 4.0e-2, 2.2]);
                  }
                  translate([4, 0, 0]) {
                    cuboid([4.0e-2, 4.0e-2, 0.2]);
                  }
                }
                translate([0, 0, 0.125]) {
                  rotate([0, 0, 15]) {
                    hull() {
                      translate([3.02, 0, 0]) {
                        cuboid([4.0e-2, 4.0e-2, 2.2]);
                      }
                      translate([4, 0, 0]) {
                        cuboid([4.0e-2, 4.0e-2, 0.2]);
                      }
                    }
                  }
                }
              }
            }
          }
          translate([0, 0, 0]) {
            rotate([0, 0, 0]) {
              hull() {
                hull() {
                  translate([3.02, 0, 0]) {
                    cuboid([4.0e-2, 4.0e-2, 2.2]);
                  }
                  translate([4, 0, 0]) {
                    cuboid([4.0e-2, 4.0e-2, 0.2]);
                  }
                }
                translate([0, 0, 0.125]) {
                  rotate([0, 0, 15]) {
                    hull() {
                      translate([3.02, 0, 0]) {
                        cuboid([4.0e-2, 4.0e-2, 2.2]);
                      }
                      translate([4, 0, 0]) {
                        cuboid([4.0e-2, 4.0e-2, 0.2]);
                      }
                    }
                  }
                }
              }
            }
          }
          translate([0, 0, 0.125]) {
            rotate([0, 0, 15]) {
              hull() {
                hull() {
                  translate([3.02, 0, 0]) {
                    cuboid([4.0e-2, 4.0e-2, 2.2]);
                  }
                  translate([4, 0, 0]) {
                    cuboid([4.0e-2, 4.0e-2, 0.2]);
                  }
                }
                translate([0, 0, 0.125]) {
                  rotate([0, 0, 15]) {
                    hull() {
                      translate([3.02, 0, 0]) {
                        cuboid([4.0e-2, 4.0e-2, 2.2]);
                      }
                      translate([4, 0, 0]) {
                        cuboid([4.0e-2, 4.0e-2, 0.2]);
                      }
                    }
                  }
                }
              }
            }
          }
          translate([0, 0, 0.25]) {
            rotate([0, 0, 30]) {
              hull() {
                hull() {
                  translate([3.02, 0, 0]) {
                    cuboid([4.0e-2, 4.0e-2, 2.2]);
                  }
                  translate([4, 0, 0]) {
                    cuboid([4.0e-2, 4.0e-2, 0.2]);
                  }
                }
                translate([0, 0, 0.125]) {
                  rotate([0, 0, 15]) {
                    hull() {
                      translate([3.02, 0, 0]) {
                        cuboid([4.0e-2, 4.0e-2, 2.2]);
                      }
                      translate([4, 0, 0]) {
                        cuboid([4.0e-2, 4.0e-2, 0.2]);
                      }
                    }
                  }
                }
              }
            }
          }
          translate([0, 0, 0.375]) {
            rotate([0, 0, 45]) {
              hull() {
                hull() {
                  translate([3.02, 0, 0]) {
                    cuboid([4.0e-2, 4.0e-2, 2.2]);
                  }
                  translate([4, 0, 0]) {
                    cuboid([4.0e-2, 4.0e-2, 0.2]);
                  }
                }
                translate([0, 0, 0.125]) {
                  rotate([0, 0, 15]) {
                    hull() {
                      translate([3.02, 0, 0]) {
                        cuboid([4.0e-2, 4.0e-2, 2.2]);
                      }
                      translate([4, 0, 0]) {
                        cuboid([4.0e-2, 4.0e-2, 0.2]);
                      }
                    }
                  }
                }
              }
            }
          }
          translate([0, 0, 0.5]) {
            rotate([0, 0, 60]) {
              hull() {
                hull() {
                  translate([3.02, 0, 0]) {
                    cuboid([4.0e-2, 4.0e-2, 2.2]);
                  }
                  translate([4, 0, 0]) {
                    cuboid([4.0e-2, 4.0e-2, 0.2]);
                  }
                }
                translate([0, 0, 0.125]) {
                  rotate([0, 0, 15]) {
                    hull() {
                      translate([3.02, 0, 0]) {
                        cuboid([4.0e-2, 4.0e-2, 2.2]);
                      }
                      translate([4, 0, 0]) {
                        cuboid([4.0e-2, 4.0e-2, 0.2]);
                      }
                    }
                  }
                }
              }
            }
          }
          translate([0, 0, 0.625]) {
            rotate([0, 0, 75]) {
              hull() {
                hull() {
                  translate([3.02, 0, 0]) {
                    cuboid([4.0e-2, 4.0e-2, 2.2]);
                  }
                  translate([4, 0, 0]) {
                    cuboid([4.0e-2, 4.0e-2, 0.2]);
                  }
                }
                translate([0, 0, 0.125]) {
                  rotate([0, 0, 15]) {
                    hull() {
                      translate([3.02, 0, 0]) {
                        cuboid([4.0e-2, 4.0e-2, 2.2]);
                      }
                      translate([4, 0, 0]) {
                        cuboid([4.0e-2, 4.0e-2, 0.2]);
                      }
                    }
                  }
                }
              }
            }
          }
          translate([0, 0, 0.75]) {
            rotate([0, 0, 90]) {
              hull() {
                hull() {
                  translate([3.02, 0, 0]) {
                    cuboid([4.0e-2, 4.0e-2, 2.2]);
                  }
                  translate([4, 0, 0]) {
                    cuboid([4.0e-2, 4.0e-2, 0.2]);
                  }
                }
                translate([0, 0, 0.125]) {
                  rotate([0, 0, 15]) {
                    hull() {
                      translate([3.02, 0, 0]) {
                        cuboid([4.0e-2, 4.0e-2, 2.2]);
                      }
                      translate([4, 0, 0]) {
                        cuboid([4.0e-2, 4.0e-2, 0.2]);
                      }
                    }
                  }
                }
              }
            }
          }
          translate([0, 0, 0.875]) {
            rotate([0, 0, 105]) {
              hull() {
                hull() {
                  translate([3.02, 0, 0]) {
                    cuboid([4.0e-2, 4.0e-2, 2.2]);
                  }
                  translate([4, 0, 0]) {
                    cuboid([4.0e-2, 4.0e-2, 0.2]);
                  }
                }
                translate([0, 0, 0.125]) {
                  rotate([0, 0, 15]) {
                    hull() {
                      translate([3.02, 0, 0]) {
                        cuboid([4.0e-2, 4.0e-2, 2.2]);
                      }
                      translate([4, 0, 0]) {
                        cuboid([4.0e-2, 4.0e-2, 0.2]);
                      }
                    }
                  }
                }
              }
            }
          }
          translate([0, 0, 1]) {
            rotate([0, 0, 120]) {
              hull() {
                hull() {
                  translate([3.02, 0, 0]) {
                    cuboid([4.0e-2, 4.0e-2, 2.2]);
                  }
                  translate([4, 0, 0]) {
                    cuboid([4.0e-2, 4.0e-2, 0.2]);
                  }
                }
                translate([0, 0, 0.125]) {
                  rotate([0, 0, 15]) {
                    hull() {
                      translate([3.02, 0, 0]) {
                        cuboid([4.0e-2, 4.0e-2, 2.2]);
                      }
                      translate([4, 0, 0]) {
                        cuboid([4.0e-2, 4.0e-2, 0.2]);
                      }
                    }
                  }
                }
              }
            }
          }
          translate([0, 0, 1.125]) {
            rotate([0, 0, 135]) {
              hull() {
                hull() {
                  translate([3.02, 0, 0]) {
                    cuboid([4.0e-2, 4.0e-2, 2.2]);
                  }
                  translate([4, 0, 0]) {
                    cuboid([4.0e-2, 4.0e-2, 0.2]);
                  }
                }
                translate([0, 0, 0.125]) {
                  rotate([0, 0, 15]) {
                    hull() {
                      translate([3.02, 0, 0]) {
                        cuboid([4.0e-2, 4.0e-2, 2.2]);
                      }
                      translate([4, 0, 0]) {
                        cuboid([4.0e-2, 4.0e-2, 0.2]);
                      }
                    }
                  }
                }
              }
            }
          }
          translate([0, 0, 1.25]) {
            rotate([0, 0, 150]) {
              hull() {
                hull() {
                  translate([3.02, 0, 0]) {
                    cuboid([4.0e-2, 4.0e-2, 2.2]);
                  }
                  translate([4, 0, 0]) {
                    cuboid([4.0e-2, 4.0e-2, 0.2]);
                  }
                }
                translate([0, 0, 0.125]) {
                  rotate([0, 0, 15]) {
                    hull() {
                      translate([3.02, 0, 0]) {
                        cuboid([4.0e-2, 4.0e-2, 2.2]);
                      }
                      translate([4, 0, 0]) {
                        cuboid([4.0e-2, 4.0e-2, 0.2]);
                      }
                    }
                  }
                }
              }
            }
          }
          translate([0, 0, 1.375]) {
            rotate([0, 0, 165]) {
              hull() {
                hull() {
                  translate([3.02, 0, 0]) {
                    cuboid([4.0e-2, 4.0e-2, 2.2]);
                  }
                  translate([4, 0, 0]) {
                    cuboid([4.0e-2, 4.0e-2, 0.2]);
                  }
                }
                translate([0, 0, 0.125]) {
                  rotate([0, 0, 15]) {
                    hull() {
                      translate([3.02, 0, 0]) {
                        cuboid([4.0e-2, 4.0e-2, 2.2]);
                      }
                      translate([4, 0, 0]) {
                        cuboid([4.0e-2, 4.0e-2, 0.2]);
                      }
                    }
                  }
                }
              }
            }
          }
          translate([0, 0, 1.5]) {
            rotate([0, 0, 180]) {
              hull() {
                hull() {
                  translate([3.02, 0, 0]) {
                    cuboid([4.0e-2, 4.0e-2, 2.2]);
                  }
                  translate([4, 0, 0]) {
                    cuboid([4.0e-2, 4.0e-2, 0.2]);
                  }
                }
                translate([0, 0, 0.125]) {
                  rotate([0, 0, 15]) {
                    hull() {
                      translate([3.02, 0, 0]) {
                        cuboid([4.0e-2, 4.0e-2, 2.2]);
                      }
                      translate([4, 0, 0]) {
                        cuboid([4.0e-2, 4.0e-2, 0.2]);
                      }
                    }
                  }
                }
              }
            }
          }
          translate([0, 0, 1.625]) {
            rotate([0, 0, 195]) {
              hull() {
                hull() {
                  translate([3.02, 0, 0]) {
                    cuboid([4.0e-2, 4.0e-2, 2.2]);
                  }
                  translate([4, 0, 0]) {
                    cuboid([4.0e-2, 4.0e-2, 0.2]);
                  }
                }
                translate([0, 0, 0.125]) {
                  rotate([0, 0, 15]) {
                    hull() {
                      translate([3.02, 0, 0]) {
                        cuboid([4.0e-2, 4.0e-2, 2.2]);
                      }
                      translate([4, 0, 0]) {
                        cuboid([4.0e-2, 4.0e-2, 0.2]);
                      }
                    }
                  }
                }
              }
            }
          }
          translate([0, 0, 1.75]) {
            rotate([0, 0, 210]) {
              hull() {
                hull() {
                  translate([3.02, 0, 0]) {
                    cuboid([4.0e-2, 4.0e-2, 2.2]);
                  }
                  translate([4, 0, 0]) {
                    cuboid([4.0e-2, 4.0e-2, 0.2]);
                  }
                }
                translate([0, 0, 0.125]) {
                  rotate([0, 0, 15]) {
                    hull() {
                      translate([3.02, 0, 0]) {
                        cuboid([4.0e-2, 4.0e-2, 2.2]);
                      }
                      translate([4, 0, 0]) {
                        cuboid([4.0e-2, 4.0e-2, 0.2]);
                      }
                    }
                  }
                }
              }
            }
          }
          translate([0, 0, 1.875]) {
            rotate([0, 0, 225]) {
              hull() {
                hull() {
                  translate([3.02, 0, 0]) {
                    cuboid([4.0e-2, 4.0e-2, 2.2]);
                  }
                  translate([4, 0, 0]) {
                    cuboid([4.0e-2, 4.0e-2, 0.2]);
                  }
                }
                translate([0, 0, 0.125]) {
                  rotate([0, 0, 15]) {
                    hull() {
                      translate([3.02, 0, 0]) {
                        cuboid([4.0e-2, 4.0e-2, 2.2]);
                      }
                      translate([4, 0, 0]) {
                        cuboid([4.0e-2, 4.0e-2, 0.2]);
                      }
                    }
                  }
                }
              }
            }
          }
          translate([0, 0, 2]) {
            rotate([0, 0, 240]) {
              hull() {
                hull() {
                  translate([3.02, 0, 0]) {
                    cuboid([4.0e-2, 4.0e-2, 2.2]);
                  }
                  translate([4, 0, 0]) {
                    cuboid([4.0e-2, 4.0e-2, 0.2]);
                  }
                }
                translate([0, 0, 0.125]) {
                  rotate([0, 0, 15]) {
                    hull() {
                      translate([3.02, 0, 0]) {
                        cuboid([4.0e-2, 4.0e-2, 2.2]);
                      }
                      translate([4, 0, 0]) {
                        cuboid([4.0e-2, 4.0e-2, 0.2]);
                      }
                    }
                  }
                }
              }
            }
          }
          translate([0, 0, 2.125]) {
            rotate([0, 0, 255]) {
              hull() {
                hull() {
                  translate([3.02, 0, 0]) {
                    cuboid([4.0e-2, 4.0e-2, 2.2]);
                  }
                  translate([4, 0, 0]) {
                    cuboid([4.0e-2, 4.0e-2, 0.2]);
                  }
                }
                translate([0, 0, 0.125]) {
                  rotate([0, 0, 15]) {
                    hull() {
                      translate([3.02, 0, 0]) {
                        cuboid([4.0e-2, 4.0e-2, 2.2]);
                      }
                      translate([4, 0, 0]) {
                        cuboid([4.0e-2, 4.0e-2, 0.2]);
                      }
                    }
                  }
                }
              }
            }
          }
          translate([0, 0, 2.25]) {
            rotate([0, 0, 270]) {
              hull() {
                hull() {
                  translate([3.02, 0, 0]) {
                    cuboid([4.0e-2, 4.0e-2, 2.2]);
                  }
                  translate([4, 0, 0]) {
                    cuboid([4.0e-2, 4.0e-2, 0.2]);
                  }
                }
                translate([0, 0, 0.125]) {
                  rotate([0, 0, 15]) {
                    hull() {
                      translate([3.02, 0, 0]) {
                        cuboid([4.0e-2, 4.0e-2, 2.2]);
                      }
                      translate([4, 0, 0]) {
                        cuboid([4.0e-2, 4.0e-2, 0.2]);
                      }
                    }
                  }
                }
              }
            }
          }
          translate([0, 0, 2.375]) {
            rotate([0, 0, 285]) {
              hull() {
                hull() {
                  translate([3.02, 0, 0]) {
                    cuboid([4.0e-2, 4.0e-2, 2.2]);
                  }
                  translate([4, 0, 0]) {
                    cuboid([4.0e-2, 4.0e-2, 0.2]);
                  }
                }
                translate([0, 0, 0.125]) {
                  rotate([0, 0, 15]) {
                    hull() {
                      translate([3.02, 0, 0]) {
                        cuboid([4.0e-2, 4.0e-2, 2.2]);
                      }
                      translate([4, 0, 0]) {
                        cuboid([4.0e-2, 4.0e-2, 0.2]);
                      }
                    }
                  }
                }
              }
            }
          }
          translate([0, 0, 2.5]) {
            rotate([0, 0, 300]) {
              hull() {
                hull() {
                  translate([3.02, 0, 0]) {
                    cuboid([4.0e-2, 4.0e-2, 2.2]);
                  }
                  translate([4, 0, 0]) {
                    cuboid([4.0e-2, 4.0e-2, 0.2]);
                  }
                }
                translate([0, 0, 0.125]) {
                  rotate([0, 0, 15]) {
                    hull() {
                      translate([3.02, 0, 0]) {
                        cuboid([4.0e-2, 4.0e-2, 2.2]);
                      }
                      translate([4, 0, 0]) {
                        cuboid([4.0e-2, 4.0e-2, 0.2]);
                      }
                    }
                  }
                }
              }
            }
          }
          translate([0, 0, 2.625]) {
            rotate([0, 0, 315]) {
              hull() {
                hull() {
                  translate([3.02, 0, 0]) {
                    cuboid([4.0e-2, 4.0e-2, 2.2]);
                  }
                  translate([4, 0, 0]) {
                    cuboid([4.0e-2, 4.0e-2, 0.2]);
                  }
                }
                translate([0, 0, 0.125]) {
                  rotate([0, 0, 15]) {
                    hull() {
                      translate([3.02, 0, 0]) {
                        cuboid([4.0e-2, 4.0e-2, 2.2]);
                      }
                      translate([4, 0, 0]) {
                        cuboid([4.0e-2, 4.0e-2, 0.2]);
                      }
                    }
                  }
                }
              }
            }
          }
          translate([0, 0, 2.75]) {
            rotate([0, 0, 330]) {
              hull() {
                hull() {
                  translate([3.02, 0, 0]) {
                    cuboid([4.0e-2, 4.0e-2, 2.2]);
                  }
                  translate([4, 0, 0]) {
                    cuboid([4.0e-2, 4.0e-2, 0.2]);
                  }
                }
                translate([0, 0, 0.125]) {
                  rotate([0, 0, 15]) {
                    hull() {
                      translate([3.02, 0, 0]) {
                        cuboid([4.0e-2, 4.0e-2, 2.2]);
                      }
                      translate([4, 0, 0]) {
                        cuboid([4.0e-2, 4.0e-2, 0.2]);
                      }
                    }
                  }
                }
              }
            }
          }
          translate([0, 0, 2.875]) {
            rotate([0, 0, 345]) {
              hull() {
                hull() {
                  translate([3.02, 0, 0]) {
                    cuboid([4.0e-2, 4.0e-2, 2.2]);
                  }
                  translate([4, 0, 0]) {
                    cuboid([4.0e-2, 4.0e-2, 0.2]);
                  }
                }
                translate([0, 0, 0.125]) {
                  rotate([0, 0, 15]) {
                    hull() {
                      translate([3.02, 0, 0]) {
                        cuboid([4.0e-2, 4.0e-2, 2.2]);
                      }
                      translate([4, 0, 0]) {
                        cuboid([4.0e-2, 4.0e-2, 0.2]);
                      }
                    }
                  }
                }
              }
            }
          }
        }
        translate([0, 0, -7.45]) {
          zcyl(r = 4.1, l = 14.9);
        }
      }
    }
  }
}
$fn = 50;