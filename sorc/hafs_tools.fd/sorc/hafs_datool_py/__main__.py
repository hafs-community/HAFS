"""python -m hafs_datool TOOL [args]: run a hafs_datool tool, e.g.

    export PYTHONPATH=${py_dir}:${PYTHONPATH}     # py_dir: the folder holding the hafs_datool package
    srun -n 48 python -u -m hafs_datool vortexreplace --tcvital tmpvit --in_date 2024100518 ...

(prepend py_dir: replacing PYTHONPATH drops the environment's numpy, netCDF4, ...)

The package also runs under another folder name, e.g. as sorc/hafs_tools.fd/sorc/hafs_datool_py
in HAFS: python -m hafs_datool_py TOOL ... with that sorc folder on PYTHONPATH.

authors and history:
     -- 202611, Python version created by Yonghui Weng
"""

import importlib
import sys

# tool -> module[:function] (default function main)
TOOLS = {"vortexreplace": "vortexreplace", "remap": "domainmerge", "fftw_iau": "fftw_iau",
         "u_update_ua": "u_ua:main_u2ua", "ua_update_u": "u_ua:main_ua2u",
         "hafsvi_preproc": "vi_preproc", "hafsvi_postproc": "vi_postproc", "hafsvi": "hafsvi", "vi_storm": "vi_storm",
         "enmean_recenter": "enmean_recenter"}


def main():
    if len(sys.argv) < 2 or sys.argv[1] not in TOOLS:
        sys.exit(f"usage: python -m hafs_datool {{{','.join(TOOLS)}}} [args]   (TOOL --help for its arguments)")
    tool = sys.argv.pop(1)
    sys.argv[0] = f"hafs_datool {tool}"
    module, _, func = TOOLS[tool].partition(":")
    mod = importlib.import_module(f".{module}", __package__)   # relative: any folder name
    getattr(mod, func or "main")()


if __name__ == "__main__":
    main()
