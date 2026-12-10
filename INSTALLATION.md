# Building and testing from source

Run the build commands from the repository root.
The commands below target Accelerate 1.4 and GHC 9.10.3.
For the Cabal commands, use `cabal-install` 3.10.2.0 or newer.

## CPU backend

### Install system dependencies

Ubuntu:
```sh
sudo apt update
sudo apt install build-essential pkg-config clang libffi-dev libblas-dev liblapack-dev
```

### Run the native tests

With Cabal:

```sh
cabal update
cabal test test-llvm-native -f+llvm-cpu -f-llvm-ptx --test-show-details=direct
```

With Stack, the project configuration selects GHC 9.10.3 and enables only the CPU backend:

```sh
stack --stack-yaml stack-9.10.yaml test accelerate-blas:test-llvm-native
```

If you already use a Nix development shell that provides GHC and these libraries,
pass `--no-nix --system-ghc --no-install-ghc` to Stack.

## NVIDIA PTX backend

### Install system dependencies

Use a CUDA-capable NVIDIA GPU and a driver compatible with your CUDA Toolkit.
Follow the [NVIDIA Linux installation guide](https://docs.nvidia.com/cuda/cuda-installation-guide-linux/)
to configure the driver and NVIDIA APT repository for your distribution and release.
Once the repository is configured, install the toolkit, which includes cuBLAS:

```sh
sudo apt update
sudo apt install build-essential pkg-config clang cuda-toolkit
```

PTX requires Clang 16 or newer with the NVPTX target.
Check the driver, toolkit and compiler before building:

```sh
nvidia-smi
nvcc --version
clang --version
clang --print-targets | grep nvptx
```

If your distribution provides an older Clang, see the [accelerate-llvm setup instructions](https://github.com/AccelerateHS/accelerate-llvm#dependencies).

### Run the PTX tests

```sh
cabal update
cabal test test-llvm-ptx -f-llvm-cpu -f+llvm-ptx --test-show-details=direct
```
