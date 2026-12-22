include <BOSL2/std.scad>

union() {
  difference() {
    union() {
      union() {
        union() {
          union() {
            translate([0, -36, 0]) {
              cube([2.4, 72, 26]);
            }
            translate([21.2, -36, 0]) {
              cube([3.2, 72, 26]);
            }
          }
          translate([24.2, -10, 0]) {
            cube([0.6, 20, 26]);
          }
        }
        union() {
          union() {
            union() {
              translate([5.2, 6, 0]) {
                cube([1.2, 30, 26]);
              }
              translate([9.2, 6, 0]) {
                cube([1.2, 30, 26]);
              }
              translate([13.2, 6, 0]) {
                cube([1.2, 30, 26]);
              }
              translate([17.2, 6, 0]) {
                cube([1.2, 30, 26]);
              }
            }
            union() {
              translate([2.2, 33, 0]) {
                cube([3.2, 3, 26]);
              }
              translate([10.2, 33, 0]) {
                cube([3.2, 3, 26]);
              }
              translate([18.2, 33, 0]) {
                cube([3.2, 3, 26]);
              }
            }
          }
          union() {
            translate([6.2, 6, 0]) {
              cube([3.2, 3, 26]);
            }
            translate([14.2, 6, 0]) {
              cube([3.2, 3, 26]);
            }
          }
        }
      }
      mirror([0, 1, 0]) {
        union() {
          union() {
            union() {
              translate([5.2, 6, 0]) {
                cube([1.2, 30, 26]);
              }
              translate([9.2, 6, 0]) {
                cube([1.2, 30, 26]);
              }
              translate([13.2, 6, 0]) {
                cube([1.2, 30, 26]);
              }
              translate([17.2, 6, 0]) {
                cube([1.2, 30, 26]);
              }
            }
            union() {
              translate([2.2, 33, 0]) {
                cube([3.2, 3, 26]);
              }
              translate([10.2, 33, 0]) {
                cube([3.2, 3, 26]);
              }
              translate([18.2, 33, 0]) {
                cube([3.2, 3, 26]);
              }
            }
          }
          union() {
            translate([6.2, 6, 0]) {
              cube([3.2, 3, 26]);
            }
            translate([14.2, 6, 0]) {
              cube([3.2, 3, 26]);
            }
          }
        }
      }
    }
    hull() {
      translate([12, 0, 13]) {
        xcyl(r = 4.7, l = 40);
      }
      translate([12, 0, 60]) {
        xcyl(r = 4.7, l = 40);
      }
    }
  }
  translate([12, -60, 0]) {
    union() {
      union() {
        cylinder(h = 8, r = 11.5, $fn = 6);
        translate([0, 0, 8]) {
          cylinder(h = 0.6, r = 4.2);
        }
      }
      translate([0, 0, 55]) {
        union() {
          translate([0, 0, -23.5]) {
            cyl(r = 3.05, h = 47, chamfer = 0.4);
          }
          intersection() {
            union() {
              translate([0, 0, -48]) {
                rotate([0, 0, -5760]) {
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
              translate([0, 0, -47.875]) {
                rotate([0, 0, -5745]) {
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
              translate([0, 0, -47.75]) {
                rotate([0, 0, -5730]) {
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
              translate([0, 0, -47.625]) {
                rotate([0, 0, -5715]) {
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
              translate([0, 0, -47.5]) {
                rotate([0, 0, -5700]) {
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
              translate([0, 0, -47.375]) {
                rotate([0, 0, -5685]) {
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
              translate([0, 0, -47.25]) {
                rotate([0, 0, -5670]) {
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
              translate([0, 0, -47.125]) {
                rotate([0, 0, -5655]) {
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
              translate([0, 0, -47]) {
                rotate([0, 0, -5640]) {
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
              translate([0, 0, -46.875]) {
                rotate([0, 0, -5625]) {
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
              translate([0, 0, -46.75]) {
                rotate([0, 0, -5610]) {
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
              translate([0, 0, -46.625]) {
                rotate([0, 0, -5595]) {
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
              translate([0, 0, -46.5]) {
                rotate([0, 0, -5580]) {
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
              translate([0, 0, -46.375]) {
                rotate([0, 0, -5565]) {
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
              translate([0, 0, -46.25]) {
                rotate([0, 0, -5550]) {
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
              translate([0, 0, -46.125]) {
                rotate([0, 0, -5535]) {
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
              translate([0, 0, -46]) {
                rotate([0, 0, -5520]) {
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
              translate([0, 0, -45.875]) {
                rotate([0, 0, -5505]) {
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
              translate([0, 0, -45.75]) {
                rotate([0, 0, -5490]) {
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
              translate([0, 0, -45.625]) {
                rotate([0, 0, -5475]) {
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
              translate([0, 0, -45.5]) {
                rotate([0, 0, -5460]) {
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
              translate([0, 0, -45.375]) {
                rotate([0, 0, -5445]) {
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
              translate([0, 0, -45.25]) {
                rotate([0, 0, -5430]) {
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
              translate([0, 0, -45.125]) {
                rotate([0, 0, -5415]) {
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
              translate([0, 0, -45]) {
                rotate([0, 0, -5400]) {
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
              translate([0, 0, -44.875]) {
                rotate([0, 0, -5385]) {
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
              translate([0, 0, -44.75]) {
                rotate([0, 0, -5370]) {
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
              translate([0, 0, -44.625]) {
                rotate([0, 0, -5355]) {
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
              translate([0, 0, -44.5]) {
                rotate([0, 0, -5340]) {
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
              translate([0, 0, -44.375]) {
                rotate([0, 0, -5325]) {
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
              translate([0, 0, -44.25]) {
                rotate([0, 0, -5310]) {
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
              translate([0, 0, -44.125]) {
                rotate([0, 0, -5295]) {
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
              translate([0, 0, -44]) {
                rotate([0, 0, -5280]) {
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
              translate([0, 0, -43.875]) {
                rotate([0, 0, -5265]) {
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
              translate([0, 0, -43.75]) {
                rotate([0, 0, -5250]) {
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
              translate([0, 0, -43.625]) {
                rotate([0, 0, -5235]) {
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
              translate([0, 0, -43.5]) {
                rotate([0, 0, -5220]) {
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
              translate([0, 0, -43.375]) {
                rotate([0, 0, -5205]) {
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
              translate([0, 0, -43.25]) {
                rotate([0, 0, -5190]) {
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
              translate([0, 0, -43.125]) {
                rotate([0, 0, -5175]) {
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
              translate([0, 0, -43]) {
                rotate([0, 0, -5160]) {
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
              translate([0, 0, -42.875]) {
                rotate([0, 0, -5145]) {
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
              translate([0, 0, -42.75]) {
                rotate([0, 0, -5130]) {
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
              translate([0, 0, -42.625]) {
                rotate([0, 0, -5115]) {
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
              translate([0, 0, -42.5]) {
                rotate([0, 0, -5100]) {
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
              translate([0, 0, -42.375]) {
                rotate([0, 0, -5085]) {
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
              translate([0, 0, -42.25]) {
                rotate([0, 0, -5070]) {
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
              translate([0, 0, -42.125]) {
                rotate([0, 0, -5055]) {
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
              translate([0, 0, -42]) {
                rotate([0, 0, -5040]) {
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
              translate([0, 0, -41.875]) {
                rotate([0, 0, -5025]) {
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
              translate([0, 0, -41.75]) {
                rotate([0, 0, -5010]) {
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
              translate([0, 0, -41.625]) {
                rotate([0, 0, -4995]) {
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
              translate([0, 0, -41.5]) {
                rotate([0, 0, -4980]) {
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
              translate([0, 0, -41.375]) {
                rotate([0, 0, -4965]) {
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
              translate([0, 0, -41.25]) {
                rotate([0, 0, -4950]) {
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
              translate([0, 0, -41.125]) {
                rotate([0, 0, -4935]) {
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
              translate([0, 0, -41]) {
                rotate([0, 0, -4920]) {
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
              translate([0, 0, -40.875]) {
                rotate([0, 0, -4905]) {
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
              translate([0, 0, -40.75]) {
                rotate([0, 0, -4890]) {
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
              translate([0, 0, -40.625]) {
                rotate([0, 0, -4875]) {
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
              translate([0, 0, -40.5]) {
                rotate([0, 0, -4860]) {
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
              translate([0, 0, -40.375]) {
                rotate([0, 0, -4845]) {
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
              translate([0, 0, -40.25]) {
                rotate([0, 0, -4830]) {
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
              translate([0, 0, -40.125]) {
                rotate([0, 0, -4815]) {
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
              translate([0, 0, -40]) {
                rotate([0, 0, -4800]) {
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
              translate([0, 0, -39.875]) {
                rotate([0, 0, -4785]) {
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
              translate([0, 0, -39.75]) {
                rotate([0, 0, -4770]) {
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
              translate([0, 0, -39.625]) {
                rotate([0, 0, -4755]) {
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
              translate([0, 0, -39.5]) {
                rotate([0, 0, -4740]) {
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
              translate([0, 0, -39.375]) {
                rotate([0, 0, -4725]) {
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
              translate([0, 0, -39.25]) {
                rotate([0, 0, -4710]) {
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
              translate([0, 0, -39.125]) {
                rotate([0, 0, -4695]) {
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
              translate([0, 0, -39]) {
                rotate([0, 0, -4680]) {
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
              translate([0, 0, -38.875]) {
                rotate([0, 0, -4665]) {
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
              translate([0, 0, -38.75]) {
                rotate([0, 0, -4650]) {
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
              translate([0, 0, -38.625]) {
                rotate([0, 0, -4635]) {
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
              translate([0, 0, -38.5]) {
                rotate([0, 0, -4620]) {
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
              translate([0, 0, -38.375]) {
                rotate([0, 0, -4605]) {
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
              translate([0, 0, -38.25]) {
                rotate([0, 0, -4590]) {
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
              translate([0, 0, -38.125]) {
                rotate([0, 0, -4575]) {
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
              translate([0, 0, -38]) {
                rotate([0, 0, -4560]) {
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
              translate([0, 0, -37.875]) {
                rotate([0, 0, -4545]) {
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
              translate([0, 0, -37.75]) {
                rotate([0, 0, -4530]) {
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
              translate([0, 0, -37.625]) {
                rotate([0, 0, -4515]) {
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
              translate([0, 0, -37.5]) {
                rotate([0, 0, -4500]) {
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
              translate([0, 0, -37.375]) {
                rotate([0, 0, -4485]) {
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
              translate([0, 0, -37.25]) {
                rotate([0, 0, -4470]) {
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
              translate([0, 0, -37.125]) {
                rotate([0, 0, -4455]) {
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
              translate([0, 0, -37]) {
                rotate([0, 0, -4440]) {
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
              translate([0, 0, -36.875]) {
                rotate([0, 0, -4425]) {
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
              translate([0, 0, -36.75]) {
                rotate([0, 0, -4410]) {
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
              translate([0, 0, -36.625]) {
                rotate([0, 0, -4395]) {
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
              translate([0, 0, -36.5]) {
                rotate([0, 0, -4380]) {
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
              translate([0, 0, -36.375]) {
                rotate([0, 0, -4365]) {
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
              translate([0, 0, -36.25]) {
                rotate([0, 0, -4350]) {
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
              translate([0, 0, -36.125]) {
                rotate([0, 0, -4335]) {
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
              translate([0, 0, -36]) {
                rotate([0, 0, -4320]) {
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
              translate([0, 0, -35.875]) {
                rotate([0, 0, -4305]) {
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
              translate([0, 0, -35.75]) {
                rotate([0, 0, -4290]) {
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
              translate([0, 0, -35.625]) {
                rotate([0, 0, -4275]) {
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
              translate([0, 0, -35.5]) {
                rotate([0, 0, -4260]) {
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
              translate([0, 0, -35.375]) {
                rotate([0, 0, -4245]) {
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
              translate([0, 0, -35.25]) {
                rotate([0, 0, -4230]) {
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
              translate([0, 0, -35.125]) {
                rotate([0, 0, -4215]) {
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
              translate([0, 0, -35]) {
                rotate([0, 0, -4200]) {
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
              translate([0, 0, -34.875]) {
                rotate([0, 0, -4185]) {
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
              translate([0, 0, -34.75]) {
                rotate([0, 0, -4170]) {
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
              translate([0, 0, -34.625]) {
                rotate([0, 0, -4155]) {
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
              translate([0, 0, -34.5]) {
                rotate([0, 0, -4140]) {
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
              translate([0, 0, -34.375]) {
                rotate([0, 0, -4125]) {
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
              translate([0, 0, -34.25]) {
                rotate([0, 0, -4110]) {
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
              translate([0, 0, -34.125]) {
                rotate([0, 0, -4095]) {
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
              translate([0, 0, -34]) {
                rotate([0, 0, -4080]) {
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
              translate([0, 0, -33.875]) {
                rotate([0, 0, -4065]) {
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
              translate([0, 0, -33.75]) {
                rotate([0, 0, -4050]) {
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
              translate([0, 0, -33.625]) {
                rotate([0, 0, -4035]) {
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
              translate([0, 0, -33.5]) {
                rotate([0, 0, -4020]) {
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
              translate([0, 0, -33.375]) {
                rotate([0, 0, -4005]) {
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
              translate([0, 0, -33.25]) {
                rotate([0, 0, -3990]) {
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
              translate([0, 0, -33.125]) {
                rotate([0, 0, -3975]) {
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
              translate([0, 0, -33]) {
                rotate([0, 0, -3960]) {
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
              translate([0, 0, -32.875]) {
                rotate([0, 0, -3945]) {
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
              translate([0, 0, -32.75]) {
                rotate([0, 0, -3930]) {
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
              translate([0, 0, -32.625]) {
                rotate([0, 0, -3915]) {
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
              translate([0, 0, -32.5]) {
                rotate([0, 0, -3900]) {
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
              translate([0, 0, -32.375]) {
                rotate([0, 0, -3885]) {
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
              translate([0, 0, -32.25]) {
                rotate([0, 0, -3870]) {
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
              translate([0, 0, -32.125]) {
                rotate([0, 0, -3855]) {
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
              translate([0, 0, -32]) {
                rotate([0, 0, -3840]) {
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
              translate([0, 0, -31.875]) {
                rotate([0, 0, -3825]) {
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
              translate([0, 0, -31.75]) {
                rotate([0, 0, -3810]) {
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
              translate([0, 0, -31.625]) {
                rotate([0, 0, -3795]) {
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
              translate([0, 0, -31.5]) {
                rotate([0, 0, -3780]) {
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
              translate([0, 0, -31.375]) {
                rotate([0, 0, -3765]) {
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
              translate([0, 0, -31.25]) {
                rotate([0, 0, -3750]) {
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
              translate([0, 0, -31.125]) {
                rotate([0, 0, -3735]) {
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
              translate([0, 0, -31]) {
                rotate([0, 0, -3720]) {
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
              translate([0, 0, -30.875]) {
                rotate([0, 0, -3705]) {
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
              translate([0, 0, -30.75]) {
                rotate([0, 0, -3690]) {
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
              translate([0, 0, -30.625]) {
                rotate([0, 0, -3675]) {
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
              translate([0, 0, -30.5]) {
                rotate([0, 0, -3660]) {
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
              translate([0, 0, -30.375]) {
                rotate([0, 0, -3645]) {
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
              translate([0, 0, -30.25]) {
                rotate([0, 0, -3630]) {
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
              translate([0, 0, -30.125]) {
                rotate([0, 0, -3615]) {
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
              translate([0, 0, -30]) {
                rotate([0, 0, -3600]) {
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
              translate([0, 0, -29.875]) {
                rotate([0, 0, -3585]) {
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
              translate([0, 0, -29.75]) {
                rotate([0, 0, -3570]) {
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
              translate([0, 0, -29.625]) {
                rotate([0, 0, -3555]) {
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
              translate([0, 0, -29.5]) {
                rotate([0, 0, -3540]) {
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
              translate([0, 0, -29.375]) {
                rotate([0, 0, -3525]) {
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
              translate([0, 0, -29.25]) {
                rotate([0, 0, -3510]) {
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
              translate([0, 0, -29.125]) {
                rotate([0, 0, -3495]) {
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
              translate([0, 0, -29]) {
                rotate([0, 0, -3480]) {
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
              translate([0, 0, -28.875]) {
                rotate([0, 0, -3465]) {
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
              translate([0, 0, -28.75]) {
                rotate([0, 0, -3450]) {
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
              translate([0, 0, -28.625]) {
                rotate([0, 0, -3435]) {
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
              translate([0, 0, -28.5]) {
                rotate([0, 0, -3420]) {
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
              translate([0, 0, -28.375]) {
                rotate([0, 0, -3405]) {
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
              translate([0, 0, -28.25]) {
                rotate([0, 0, -3390]) {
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
              translate([0, 0, -28.125]) {
                rotate([0, 0, -3375]) {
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
              translate([0, 0, -28]) {
                rotate([0, 0, -3360]) {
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
              translate([0, 0, -27.875]) {
                rotate([0, 0, -3345]) {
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
              translate([0, 0, -27.75]) {
                rotate([0, 0, -3330]) {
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
              translate([0, 0, -27.625]) {
                rotate([0, 0, -3315]) {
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
              translate([0, 0, -27.5]) {
                rotate([0, 0, -3300]) {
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
              translate([0, 0, -27.375]) {
                rotate([0, 0, -3285]) {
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
              translate([0, 0, -27.25]) {
                rotate([0, 0, -3270]) {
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
              translate([0, 0, -27.125]) {
                rotate([0, 0, -3255]) {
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
              translate([0, 0, -27]) {
                rotate([0, 0, -3240]) {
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
              translate([0, 0, -26.875]) {
                rotate([0, 0, -3225]) {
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
              translate([0, 0, -26.75]) {
                rotate([0, 0, -3210]) {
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
              translate([0, 0, -26.625]) {
                rotate([0, 0, -3195]) {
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
              translate([0, 0, -26.5]) {
                rotate([0, 0, -3180]) {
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
              translate([0, 0, -26.375]) {
                rotate([0, 0, -3165]) {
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
              translate([0, 0, -26.25]) {
                rotate([0, 0, -3150]) {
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
              translate([0, 0, -26.125]) {
                rotate([0, 0, -3135]) {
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
              translate([0, 0, -26]) {
                rotate([0, 0, -3120]) {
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
              translate([0, 0, -25.875]) {
                rotate([0, 0, -3105]) {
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
              translate([0, 0, -25.75]) {
                rotate([0, 0, -3090]) {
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
              translate([0, 0, -25.625]) {
                rotate([0, 0, -3075]) {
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
              translate([0, 0, -25.5]) {
                rotate([0, 0, -3060]) {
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
              translate([0, 0, -25.375]) {
                rotate([0, 0, -3045]) {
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
              translate([0, 0, -25.25]) {
                rotate([0, 0, -3030]) {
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
              translate([0, 0, -25.125]) {
                rotate([0, 0, -3015]) {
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
              translate([0, 0, -25]) {
                rotate([0, 0, -3000]) {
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
              translate([0, 0, -24.875]) {
                rotate([0, 0, -2985]) {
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
              translate([0, 0, -24.75]) {
                rotate([0, 0, -2970]) {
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
              translate([0, 0, -24.625]) {
                rotate([0, 0, -2955]) {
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
              translate([0, 0, -24.5]) {
                rotate([0, 0, -2940]) {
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
              translate([0, 0, -24.375]) {
                rotate([0, 0, -2925]) {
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
              translate([0, 0, -24.25]) {
                rotate([0, 0, -2910]) {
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
              translate([0, 0, -24.125]) {
                rotate([0, 0, -2895]) {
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
              translate([0, 0, -24]) {
                rotate([0, 0, -2880]) {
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
              translate([0, 0, -23.875]) {
                rotate([0, 0, -2865]) {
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
              translate([0, 0, -23.75]) {
                rotate([0, 0, -2850]) {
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
              translate([0, 0, -23.625]) {
                rotate([0, 0, -2835]) {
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
              translate([0, 0, -23.5]) {
                rotate([0, 0, -2820]) {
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
              translate([0, 0, -23.375]) {
                rotate([0, 0, -2805]) {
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
              translate([0, 0, -23.25]) {
                rotate([0, 0, -2790]) {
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
              translate([0, 0, -23.125]) {
                rotate([0, 0, -2775]) {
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
              translate([0, 0, -23]) {
                rotate([0, 0, -2760]) {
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
              translate([0, 0, -22.875]) {
                rotate([0, 0, -2745]) {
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
              translate([0, 0, -22.75]) {
                rotate([0, 0, -2730]) {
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
              translate([0, 0, -22.625]) {
                rotate([0, 0, -2715]) {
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
              translate([0, 0, -22.5]) {
                rotate([0, 0, -2700]) {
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
              translate([0, 0, -22.375]) {
                rotate([0, 0, -2685]) {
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
              translate([0, 0, -22.25]) {
                rotate([0, 0, -2670]) {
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
              translate([0, 0, -22.125]) {
                rotate([0, 0, -2655]) {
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
              translate([0, 0, -22]) {
                rotate([0, 0, -2640]) {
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
              translate([0, 0, -21.875]) {
                rotate([0, 0, -2625]) {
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
              translate([0, 0, -21.75]) {
                rotate([0, 0, -2610]) {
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
              translate([0, 0, -21.625]) {
                rotate([0, 0, -2595]) {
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
              translate([0, 0, -21.5]) {
                rotate([0, 0, -2580]) {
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
              translate([0, 0, -21.375]) {
                rotate([0, 0, -2565]) {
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
              translate([0, 0, -21.25]) {
                rotate([0, 0, -2550]) {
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
              translate([0, 0, -21.125]) {
                rotate([0, 0, -2535]) {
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
              translate([0, 0, -21]) {
                rotate([0, 0, -2520]) {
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
              translate([0, 0, -20.875]) {
                rotate([0, 0, -2505]) {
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
              translate([0, 0, -20.75]) {
                rotate([0, 0, -2490]) {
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
              translate([0, 0, -20.625]) {
                rotate([0, 0, -2475]) {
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
              translate([0, 0, -20.5]) {
                rotate([0, 0, -2460]) {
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
              translate([0, 0, -20.375]) {
                rotate([0, 0, -2445]) {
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
              translate([0, 0, -20.25]) {
                rotate([0, 0, -2430]) {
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
              translate([0, 0, -20.125]) {
                rotate([0, 0, -2415]) {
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
              translate([0, 0, -20]) {
                rotate([0, 0, -2400]) {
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
              translate([0, 0, -19.875]) {
                rotate([0, 0, -2385]) {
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
              translate([0, 0, -19.75]) {
                rotate([0, 0, -2370]) {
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
              translate([0, 0, -19.625]) {
                rotate([0, 0, -2355]) {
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
              translate([0, 0, -19.5]) {
                rotate([0, 0, -2340]) {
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
              translate([0, 0, -19.375]) {
                rotate([0, 0, -2325]) {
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
              translate([0, 0, -19.25]) {
                rotate([0, 0, -2310]) {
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
              translate([0, 0, -19.125]) {
                rotate([0, 0, -2295]) {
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
              translate([0, 0, -19]) {
                rotate([0, 0, -2280]) {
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
              translate([0, 0, -18.875]) {
                rotate([0, 0, -2265]) {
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
              translate([0, 0, -18.75]) {
                rotate([0, 0, -2250]) {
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
              translate([0, 0, -18.625]) {
                rotate([0, 0, -2235]) {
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
              translate([0, 0, -18.5]) {
                rotate([0, 0, -2220]) {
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
              translate([0, 0, -18.375]) {
                rotate([0, 0, -2205]) {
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
              translate([0, 0, -18.25]) {
                rotate([0, 0, -2190]) {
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
              translate([0, 0, -18.125]) {
                rotate([0, 0, -2175]) {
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
            translate([0, 0, -23.2]) {
              zcyl(r = 4.1, l = 46.4);
            }
          }
        }
      }
    }
  }
}
$fn = 50;