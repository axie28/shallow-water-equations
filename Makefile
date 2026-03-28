#  Makefile:
FC = gfortran
NETCDF_CONFIG = /sw/bookworm-x64/io_gcc/netcdf-c-4.9.2-fortran-4.6.1-cxx4-4.3.1/bin/nf-config

FFLAGS = -g -O0 -fcheck=all -Wall $(shell $(NETCDF_CONFIG) --fflags)
LIBS   = $(shell $(NETCDF_CONFIG) --flibs)

SBIN = sim.x

SSRCS = sim.f90 init.f90 integrate_u.f90 integrate_v.f90 integrate_h.f90 boundaries.f90 outcdf.f90
SOBJS = $(SSRCS:.f90=.o)

%.o: %.f90
	$(FC) -c $(FFLAGS) $<

$(SBIN): $(SOBJS)
	$(FC) -o $(SBIN) $(SOBJS) $(LIBS)

clean:
	rm -f *.o *.mod $(SBIN)

