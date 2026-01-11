su = scaling_unbalanced
sc = scaling_unbalanced_single_core
mc = scaling_unbalanced_multicore
opencl = scaling_unbalanced_opencl
cuda = scaling_unbalanced_cuda

# check_compile: src/fused_gromov_wasserstein.fut src/scaling_unbalanced.fut \
# 	src/entropic_gw.fut
# 	futhark check src/fused_gromov_wasserstein.fut
# 	futhark check src/scaling_unbalanced.fut

.PHONY: check

check:
	for i in src/*.fut; do futhark check $$i; done

all: single_core/$(sc).fut multicore/$(mc).fut opencl/$(opencl).fut cuda/$(cuda).fut

single_core/$(sc).fut: $(su).fut
	cp $(su).fut $(sc).fut
	futhark-bindgen run $(sc).fut single_core/$(sc).ml
	mv $(sc).* single_core

multicore/$(mc).fut: $(su).fut
	cp $(su).fut $(mc).fut
	futhark-bindgen run --backend multicore $(mc).fut multicore/$(mc).ml
	mv $(mc).* multicore

opencl/$(opencl).fut: $(su).fut
	cp $(su).fut $(opencl).fut
	futhark-bindgen run --backend opencl $(opencl).fut opencl/$(opencl).ml
	mv $(opencl).* opencl

cuda/$(cuda).fut: $(su).fut
	cp $(su).fut $(cuda).fut
	futhark-bindgen run --backend cuda $(cuda).fut cuda/$(cuda).ml
	mv $(cuda).* cuda

fused_gw: fused_gromov_wasserstein.fut
	futhark c --library ./fused_gromov_wasserstein.fut -o ./build/fused_gromov_wasserstein
	cd ./build; build_futhark_ffi fused_gromov_wasserstein;	cp _fused_gromov_wasserstein.cpython-310-x86_64-linux-gnu.so  ~/dropbox/PGC012_Gromov_Wasserstein/Analyses/PGC012.a34

fused_gw_cuda: fused_gromov_wasserstein.fut
	futhark cuda --library ./fused_gromov_wasserstein.fut -o ./build/fused_gromov_wasserstein_cuda
	cd ./build; build_futhark_ffi fused_gromov_wasserstein_cuda; cp _fused_gromov_wasserstein_cuda.cpython-310-x86_64-linux-gnu.so  ~/dropbox/PGC012_Gromov_Wasserstein/Analyses/PGC012.a34
