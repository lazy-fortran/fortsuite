{
  description = "The Fortran compilers that fortsuite compares, in one image for singularity";
  inputs.nixpkgs.url = "github:NixOS/nixpkgs/c844c734907996d0ba3628f9b4815934b41e6248";

  outputs = { self, nixpkgs }:
    let
      pkgs = import nixpkgs {
        system = "x86_64-linux";
        config.allowUnfree = true;
      };
      inherit (pkgs) lib;

      # The wrapper of nixpkgs gives an option that flang does not know, and has no OpenMP: its library and the module omp_lib are added
      flang = name: llvm: pkgs.runCommand name { } ''
        mkdir -p $out/bin $out/include
        cd $out/include
        for f in omp_lib.F90 omp_lib.h; do
          sed 's/@LIBOMP_VERSION_MAJOR@/5/; s/@LIBOMP_VERSION_MINOR@/0/; s/@LIBOMP_VERSION_BUILD@/20140926/; s/@LIBOMP_OMP_YEAR_MONTH@/201611/; s/@LIBOMP_BUILD_DATE@/0/' \
            $(find ${llvm.openmp.src} -name $f.var | head -1) > $f
        done
        # Since version 23 the intrinsic modules belong to the library, where the wrapper does not look
        own=$(readlink -f ${flangWrapper llvm}/resource-root/lib/../../finclude/flang/x86_64-unknown-linux-gnu || true)
        [ -d "$own" ] && own="-fintrinsic-modules-path $own" || own=
        ${flangWrapper llvm}/bin/flang $own -fsyntax-only omp_lib.F90
        printf '#!%s\nexec %s %s -I%s "$@"\n' ${pkgs.bash}/bin/bash ${flangWrapper llvm}/bin/flang "$own" $out/include > $out/bin/${name}
        chmod +x $out/bin/${name}
      '';
      flangWrapper = llvm: llvm.flang.overrideAttrs (old: {
        postFixup = (old.postFixup or "") + ''
          sed -i "s/ '-mtls-dialect=gnu2'//" $out/nix-support/add-local-cc-cflags-before.sh
          echo " -L${pkgs.gcc16.cc.lib}/lib -L${llvm.openmp}/lib" >> $out/nix-support/cc-ldflags
        '';
      });

      intel = (pkgs.intel-oneapi-toolkit.override { components = [ "intel.oneapi.lin.ifort-compiler" ]; }).overrideAttrs (old: {
        buildInputs = (old.buildInputs or [ ]) ++ [ pkgs.zlib ];
        autoPatchelfIgnoreMissingDeps = [ "*" ];     # of the debugger and MPI, which come along
      });

      nvidia = pkgs.stdenv.mkDerivation rec {
        pname = "nvhpc-compilers";
        version = "26.11";
        src = pkgs.fetchurl {
          url = "https://developer.download.nvidia.com/hpc-sdk/ubuntu/amd64/nvhpc-26-11_26.11-0_amd64.deb";
          sha256 = "3fdcae555ce694bab20f6eb16a540fc84ecf8b927b3558d5b439f64976bef712";
        };
        nativeBuildInputs = [ pkgs.dpkg pkgs.autoPatchelfHook pkgs.glibc.bin pkgs.util-linux ];
        buildInputs = [ pkgs.stdenv.cc.cc.lib pkgs.zlib pkgs.ncurses pkgs.numactl pkgs.libxml2 pkgs.zstd ];
        autoPatchelfIgnoreMissingDeps = true;         # libraries of CUDA, which no program here needs
        dontStrip = true;
        unpackPhase = ''
          dpkg-deb --fsys-tarfile $src | tar x --wildcards './opt/nvidia/hpc_sdk/Linux_x86_64/26.11/compilers/*'
        '';
        # The driver looks for its parts in VERSION/compilers. localrc tells it where gcc and the C library are
        dontAutoPatchelf = true;
        installPhase = ''
          mkdir -p $out/${version}
          mv opt/nvidia/hpc_sdk/Linux_x86_64/26.11/compilers $out/${version}
          rm -rf $out/${version}/compilers/{doc,man}
        '';
        postFixup = ''
          autoPatchelf $out
          bin=$out/${version}/compilers/bin
          bash $bin/makelocalrc -x $bin -no-cuda -skip-sanity -gcc ${pkgs.gcc16}/bin/gcc -gpp ${pkgs.gcc16}/bin/g++ -g77 ${pkgs.gfortran16}/bin/gfortran
          sed -i 's#^set DEF\(LIB\|STDOBJ\)DIR=.*#set DEF\1DIR=${pkgs.glibc}/lib;#; s#^set LC=#&-L${pkgs.gcc16.cc.lib}/lib #' $bin/localrc
          cat $bin/localrc
        '';
      };

      # Each under a name with its version, because all are in one folder
      named = name: file: pkgs.runCommand name { } "mkdir -p $out/bin; ln -s ${file} $out/bin/${name}";
      compilers = [
        (named "gfortran13" "${pkgs.gfortran13}/bin/gfortran")
        (named "gfortran14" "${pkgs.gfortran14}/bin/gfortran")
        (named "gfortran15" "${pkgs.gfortran15}/bin/gfortran")
        (named "gfortran16" "${pkgs.gfortran16}/bin/gfortran")
        (flang "flang22" pkgs.llvmPackages_22)
        (flang "flang23" pkgs.llvmPackages_23)
        (pkgs.writeShellScriptBin "lfortran" ''
          export LFORTRAN_OPENMP_LIB_DIR=${pkgs.llvmPackages.openmp}/lib
          exec ${pkgs.lfortran}/bin/lfortran "$@"
        '')
        (named "ifx" "${intel}/compiler/latest/bin/ifx")
      ];
      nvfortran = named "nvfortran" "${nvidia}/${nvidia.version}/compilers/bin/nvfortran";

      root = compilers: pkgs.buildEnv {
        name = "fortran-compilers";
        paths = compilers ++ [ pkgs.gcc16 pkgs.binutils pkgs.bashInteractive pkgs.coreutils pkgs.gnused pkgs.gnugrep pkgs.gawk pkgs.findutils pkgs.gnutar pkgs.zstd ];
        pathsToLink = [ "/bin" ];
        ignoreCollisions = true;
      };

      # /nix/store, /bin, the libraries that ffc needs, and the folders that singularity fills
      image = root: pkgs.runCommand "fortran-compilers.sqfs" { nativeBuildInputs = [ pkgs.squashfsTools ]; } ''
        mkdir -p image/{nix/store,lib64,cases,work,etc,tmp,proc,sys,dev,run,var/tmp,home,usr}
        xargs cp -a -t image/nix/store < ${pkgs.closureInfo { rootPaths = [ root ]; }}/store-paths
        ln -s ${root}/bin image/bin
        ln -s ${root}/bin image/usr/bin
        mkdir image/usr/lib
        ln -s ${pkgs.glibc}/lib image/usr/lib/x86_64-linux-gnu         # where flang looks for crt1.o
        ln -s ${pkgs.gcc16.cc}/lib/gcc/*/*/crt*.o image/usr/lib                   # and for crtbegin.o
        ln -s ${pkgs.glibc}/lib/{ld-linux-x86-64.so.2,libc.so.6,libm.so.6} image/lib64
        cp -a ${pkgs.gfortran16.cc.lib}/lib/lib{gfortran,gomp,gcc_s,quadmath}.so.* image/lib64
        touch image/etc/{passwd,group,resolv.conf,hosts,localtime}
        mksquashfs image $out -comp gzip -all-root -no-progress -processors $NIX_BUILD_CORES
      '';
    in
    {
      packages.x86_64-linux = {
        tools = root (compilers ++ [ nvfortran ]);   # the folder bin itself
        default = image (root (compilers ++ [ nvfortran ]));
        free = image (root compilers);                # without the 5 GB of NVIDIA
        nvidia = image (root [ nvfortran ]);
      };
    };
}
