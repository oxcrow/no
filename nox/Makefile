no=./no

all: build
build:
	@echo "# Building in DEBUG mode. (Expect performance to be SLOW!)"
	@echo "# For distribution or benchmarking, build RELEASE mode."
	@echo "# To aid in debugging and development,"
	@echo "#   + Compiling with TCC compiler.(--cc:tcc)"
	@echo "#   + Threading is disabled.(--threads:off)"
	@echo "# ~"
	@echo -n "$$ "
	nim c --nimcache:/dev/shm/nimcache --verbosity:0 -o:no src/nox.nim

clean:
	-rm no

run: runapp
runapp:
	@$(no) compile wtf.no
runlsp:
	@$(no) tool lsp

MAKEFLAGS += --no-print-directory
.PHONY: build clean test run
