"""Python port of the HAFS DA tool (hafs_datool, sorc/hafs_tools.fd/sorc/hafs_datool).

authors and history:
     -- 202102, Fortran hafs_datool created by Yonghui Weng
     -- 202112, Fortran: added HAFSVI pre- and post-processing by Yonghui Weng
     -- 202206, Fortran: added MPI and openMP by Yonghui Weng
     -- 202306, Fortran: added vi_cloud by JungHoon Shin
     -- 202410, Fortran: added fftw_increment by JungHoon Shin, Xu Lu and Yonghui Weng
     -- 202411, Fortran: added u_update_ua by Yonghui Weng
     -- 202611, Python version created by Yonghui Weng: vortexreplace, hafsvi_preproc,
                hafsvi_postproc
     -- 202611, added remap, fftw_iau, u_update_ua and ua_update_u by Yonghui Weng
     -- 202611, added hafsvi (exhafs_atm_vi.sh in one call) by Yonghui Weng
     -- 202611, vi_storm (VI stages 1-3 of a storm in one MPI program), netCDF VI files, by Yonghui Weng
     -- 202611, enmean_recenter (ensemble mean and recenter, ens_mean_recenter.f90), by Yonghui Weng

Tools (run as `python -m hafs_datool TOOL ...`):
  vortexreplace    merge storm vortex areas into one domain   (vortexreplace.py)
  remap            merge whole domains into one domain        (domainmerge.py)
  fftw_iau         DA increments with a wave-number filter    (fftw_iau.py, decom.py)
  u_update_ua      ua, va from the D-grid winds u, v          (u_ua.py)
  ua_update_u      u, v from the earth winds ua, va           (u_ua.py)
  hafsvi_preproc   restart -> HAFS VI input                   (vi_preproc.py)
  hafsvi_postproc  HAFS VI output -> restart                  (vi_postproc.py)
  hafsvi           the whole VI: tcvitals, preproc, VI, postproc (hafsvi.py)
  vi_storm         the VI of one storm: split, anl_pert, anl_bogus or anl_combine (+ anl_enhance)
                   (vi_storm.py; vi_split, vi_pert, vi_combine, vi_enhance, vi_bogus, vi_trak)
  enmean_recenter  ensemble mean; members recentered around a control (enmean_recenter.py)

Shared modules: constants, grids (grids, file names, netCDF helpers), remap (weights and merges),
winds (D-grid <-> earth winds), tcvitals, parallel (MPI state and helpers), decom (Fourier
wave-number decomposition), vi_io (VI netCDF files, MPI layouts and the in-memory VI state).
"""
