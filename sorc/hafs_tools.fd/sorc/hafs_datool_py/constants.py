"""Constants of hafs_datool (constants.f90, earth_dist and cal_grid_weight in sub_tools.f90).

authors and history:
     -- 202102, Fortran module_structure.f90 and sub_tools.f90 created by Yonghui Weng
     -- 202611, Python version created by Yonghui Weng
"""

G = 9.81                 # constants.f90
MISSING = 9.999e20       # constants.f90
R_EARTH = 6374.0e3       # earth_dist, sub_tools.f90
DEG_KM = R_EARTH * 3.141592653589793 / 180.0 / 1000.0   # 1 deg of great circle, km (111.25)
R_SCALE = 2000.0         # exp(-r/r_scale) weights, cal_grid_weight
VMIN, VMAX = -99999.0, 9.0e7   # valid range in combine_grids_for_remap
