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
	nim c --nimcache:/dev/shm/nimcache --verbosity:0 -o:no src/main.nim

clean:
	-rm no

test:
	nimble test --cc:tcc --threads:off --nimcache:/dev/shm/nimcache-tests --outdir:/dev/shm/nimcache-tests --verbosity:0
pain:
	@# 1. Build the executable before we begin the tests
	@# 2. Search through ../test/pain for .no files
	@# 3. Sort the results so they are sorted in ascending order
	@# 4. Run each command so that we can test them one by one
	-@find ../why/pain/x0.0.0/pass/ -maxdepth 2 -type f -name "*.no" -print0 | sort -z | xargs -0 -I {} $(no) run "{}"
step:
	-@find ../why/step/x0.0.0/pass/ -maxdepth 2 -type f -name "*.no" -print0 | sort -z | xargs -0 -I {} $(no) run "{}"

run: runapp
runapp:
	@$(no) compile wtf.no
runlsp:
	@$(no) tool lsp

MAKEFLAGS += --no-print-directory
.PHONY: build clean test run
