open Configurator.V1

let () =
  main ~name:"datascript_sqlite" (fun config ->
    match Option.bind (Pkg_config.get config) (Pkg_config.query ~package:"libzstd") with
    | None -> die "pkg-config could not find libzstd"
    | Some flags ->
        Flags.write_sexp "zstd_cflags.sexp" flags.cflags;
        Flags.write_sexp "zstd_libs.sexp" flags.libs)
