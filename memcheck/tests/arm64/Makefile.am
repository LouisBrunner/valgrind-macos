
include $(top_srcdir)/Makefile.tool-tests.am

dist_noinst_SCRIPTS = filter_stderr


EXTRA_DIST = \
	bug484935.vgtest \
	partial_defined_arm64.stderr.exp \
	partial_defined_arm64.stdout.exp \
	partial_defined_arm64.vgtest

check_PROGRAMS = \
	bug484935 \
	partial_defined_arm64


AM_CFLAGS    += @FLAG_M64@
AM_CXXFLAGS  += @FLAG_M64@
AM_CCASFLAGS += @FLAG_M64@


