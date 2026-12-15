type -'a t = 'a Fs.dir * Fs.path

let of_dir d = (d, "")

let ( / ) (d, p1) p2 =
  let (Resource.T (_, ops)) = d in
  let module X = (val (Resource.get ops Fs.Pi.Dir)) in
  (d, X.join p1 p2)

let pp f (Resource.T (t, ops), p) =
  let module X = (val (Resource.get ops Fs.Pi.Dir)) in
  if p = "" then Fmt.pf f "<%a>" X.pp t
  else Fmt.pf f "<%a:%s>" X.pp t (String.escaped p)

let native (Resource.T (t, ops), p) =
  let module X = (val (Resource.get ops Fs.Pi.Dir)) in
  X.native t p

let native_exn t =
  match native t with
  | Some p -> p
  | None -> raise (Fs.err (Not_native (Fmt.str "%a" pp t)))

let split (d, p) =
  let (Resource.T (_, ops)) = d in
  let module X = (val (Resource.get ops Fs.Pi.Dir)) in
  X.split p |> Option.map (fun (dirname, basename) -> ((d, dirname), basename))

let open_in ~sw ?(follow=true) t =
  let (Resource.T (dir, ops), path) = t in
  let module X = (val (Resource.get ops Fs.Pi.Dir)) in
  try X.open_in dir ~follow ~sw path
  with Exn.Io _ as ex ->
    let bt = Printexc.get_raw_backtrace () in
    Exn.reraise_with_context ex bt "opening %a" pp t

let open_out ~sw ?(follow=true) ?(append=false) ~create t =
  let (Resource.T (dir, ops), path) = t in
  let module X = (val (Resource.get ops Fs.Pi.Dir)) in
  try X.open_out dir ~sw ~follow ~append ~create path
  with Exn.Io _ as ex ->
    let bt = Printexc.get_raw_backtrace () in
    Exn.reraise_with_context ex bt "opening %a" pp t

let open_subtree ~sw t =
  let (Resource.T (dir, ops), path) = t in
  let module X = (val (Resource.get ops Fs.Pi.Dir)) in
  try
    let sub = X.open_subtree dir ~sw path, "" in
    (sub : [`Close | `Dir] t :> [< `Close | `Dir] t)
  with Exn.Io _ as ex ->
    let bt = Printexc.get_raw_backtrace () in
    Exn.reraise_with_context ex bt "opening directory %a" pp t

let open_dir = open_subtree

let mkdir ~perm t =
  let (Resource.T (dir, ops), path) = t in
  let module X = (val (Resource.get ops Fs.Pi.Dir)) in
  try X.mkdir dir ~perm path
  with Exn.Io _ as ex ->
    let bt = Printexc.get_raw_backtrace () in
    Exn.reraise_with_context ex bt "creating directory %a" pp t

let read_dir t =
  let (Resource.T (dir, ops), path) = t in
  let module X = (val (Resource.get ops Fs.Pi.Dir)) in
  try List.sort String.compare (X.read_dir dir path)
  with Exn.Io _ as ex ->
    let bt = Printexc.get_raw_backtrace () in
    Exn.reraise_with_context ex bt "reading directory %a" pp t

let with_dir_entries t fn =
  let (Resource.T (dir, ops), path) = t in
  let module X = (val (Resource.get ops Fs.Pi.Dir)) in
  (* Note: we don't handle exceptions here as that would include the user's [fn]
     (and this is likely to be called recursively). *)
  X.with_dir_entries dir path fn

let read_dir_entries t =
  try
    with_dir_entries t List.of_seq |> List.sort (fun (_, a) (_, b) -> String.compare a b)
  with Exn.Io _ as ex ->
    let bt = Printexc.get_raw_backtrace () in
    Exn.reraise_with_context ex bt "reading directory %a" pp t

let stat ~follow t =
  let (Resource.T (dir, ops), path) = t in
  let module X = (val (Resource.get ops Fs.Pi.Dir)) in
  try X.stat ~follow dir path
  with Exn.Io _ as ex ->
    let bt = Printexc.get_raw_backtrace () in
    Exn.reraise_with_context ex bt "examining %a" pp t

let kind ~follow t =
  try ((stat ~follow t).kind :> [File.Stat.kind | `Not_found])
  with Exn.Io (Fs.E Not_found _, _) -> `Not_found

let is_file t =
  kind ~follow:true t = `Regular_file

let is_directory t =
  kind ~follow:true t = `Directory

let with_open_in ?follow path fn =
  Switch.run ~name:"with_open_in" @@ fun sw -> fn (open_in ~sw ?follow path)

let with_open_out ?follow ?append ~create path fn =
  Switch.run ~name:"with_open_out" @@ fun sw -> fn (open_out ~sw ?follow ?append ~create path)

let with_subtree path fn =
  Switch.run ~name:"with_subtree" @@ fun sw -> fn (open_subtree ~sw path)

let with_open_dir = with_subtree

let with_lines path fn =
  with_open_in path @@ fun flow ->
  let buf = Buf_read.of_flow flow ~max_size:max_int in
  fn (Buf_read.lines buf)

let load ?follow t =
  with_open_in ?follow t @@ fun flow ->
  try
    let size = File.size flow in
    if Optint.Int63.(compare size (of_int Sys.max_string_length)) = 1 then
      raise @@ Fs.err File_too_large;
    let buf =
      Buf_read.of_flow flow
        ~initial_size:(max 4096 (Optint.Int63.to_int size + 1))
        ~max_size:(Sys.max_string_length + 1)
    in
    Buf_read.take_all buf
  with Exn.Io _ as ex ->
    let bt = Printexc.get_raw_backtrace () in
    Exn.reraise_with_context ex bt "loading %a" pp t

let save ?follow ?append ~create path data =
  with_open_out ?follow ?append ~create path @@ fun flow ->
  Flow.copy_string data flow

let unlink ?(missing_ok=false) t =
  let (Resource.T (dir, ops), path) = t in
  let module X = (val (Resource.get ops Fs.Pi.Dir)) in
  try X.unlink dir path
  with
  | Exn.Io (Fs.(E (Not_found _)), _) when missing_ok -> ()
  | Exn.Io _ as ex ->
    let bt = Printexc.get_raw_backtrace () in
    Exn.reraise_with_context ex bt "removing file %a" pp t

let rmdir t =
  let (Resource.T (dir, ops), path) = t in
  let module X = (val (Resource.get ops Fs.Pi.Dir)) in
  try X.rmdir dir path
  with Exn.Io _ as ex ->
    let bt = Printexc.get_raw_backtrace () in
    Exn.reraise_with_context ex bt "removing directory %a" pp t

let catch_missing ~missing_ok fn x =
  if missing_ok then
    try fn x
    with Exn.Io (Fs.E Not_found _, _) -> ()
  else fn x

let rec rmtree ~missing_ok t =
  match kind ~follow:false t with
  | `Directory ->
    Switch.run ~name:"rmtree" (fun sw ->
        match
          let t = open_subtree ~sw t in
          t, read_dir t
        with
        | t, items -> List.iter (fun x -> rmtree ~missing_ok (t / x)) items
        | exception Exn.Io (Fs.E Not_found _, _) when missing_ok -> ()
    );
    catch_missing ~missing_ok rmdir t
  | `Not_found when missing_ok -> ()
  | _ ->
    catch_missing ~missing_ok unlink t

let rmtree ?(missing_ok=false) t =
  rmtree ~missing_ok (t :> Fs.dir_ty t)

let rename t1 t2 =
  let (dir2, new_path) = t2 in
  let (Resource.T (dir, ops), old_path) = t1 in
  let module X = (val (Resource.get ops Fs.Pi.Dir)) in
  try X.rename dir old_path (dir2 :> _ Fs.dir) new_path
  with Exn.Io _ as ex ->
    let bt = Printexc.get_raw_backtrace () in
    Exn.reraise_with_context ex bt "renaming %a to %a" pp t1 pp t2

let symlink ~link_to source =
  let (Resource.T (dir, ops), path) = source in
  let module X = (val (Resource.get ops Fs.Pi.Dir)) in
  try X.symlink dir path ~link_to
  with Exn.Io _ as ex ->
    let bt = Printexc.get_raw_backtrace () in
    Exn.reraise_with_context ex bt "creating symlink %a -> %s" pp source link_to

let chmod ~follow ~perm t =
  let (Resource.T (dir, ops), path) = t in
  let module X = (val (Resource.get ops Fs.Pi.Dir)) in
  try X.chmod dir ~follow ~perm path
  with Exn.Io _ as ex ->
    let bt = Printexc.get_raw_backtrace () in
    Exn.reraise_with_context ex bt "chmoding file %a" pp t

let rec mkdirs ?(exists_ok=false) ~perm t =
  (* Check parent exists first. *)
  split t |> Option.iter (fun (parent, _) ->
      match is_directory parent with
      | true -> ()
      | false -> mkdirs ~perm ~exists_ok:true parent
      | exception (Exn.Io _ as ex) ->
        let bt = Printexc.get_raw_backtrace () in
        Exn.reraise_with_context ex bt "creating directory %a" pp t
    );
  try mkdir ~perm t
  with Exn.Io (Fs.E Already_exists _, _) when exists_ok && is_directory t -> ()

let read_link t =
  let (Resource.T (dir, ops), path) = t in
  let module X = (val (Resource.get ops Fs.Pi.Dir)) in
  try X.read_link dir path
  with Exn.Io _ as ex ->
    let bt = Printexc.get_raw_backtrace () in
    Exn.reraise_with_context ex bt "reading target of symlink %a" pp t

let chown ~follow ?uid ?gid t =
  let (Resource.T (dir, ops), path) = t in
  let module X = (val (Resource.get ops Fs.Pi.Dir)) in
  try X.chown ~follow ?uid ?gid dir path
  with Exn.Io _ as ex ->
    let bt = Printexc.get_raw_backtrace () in
    Exn.reraise_with_context ex bt "changing ownership of %a" pp t

let sync_dir t =
  let (Resource.T (dir, ops), path) = t in
  let module X = (val (Resource.get ops Fs.Pi.Dir)) in
  try X.sync_dir dir path
  with Exn.Io _ as ex ->
    let bt = Printexc.get_raw_backtrace () in
    Exn.reraise_with_context ex bt "synchronising %a" pp t

let invalid_affix s =
  String.exists (function
    | '/' | '\\' -> true
    | _ -> false) s

let prng_key = Domain.DLS.new_key Random.State.make_self_init

let open_tmpdir ~sw ?(perm = 0o700) ?(prefix = "tmp-") ?(suffix = "")
    ?(keep = false) dir =
  if invalid_affix prefix then Fmt.invalid_arg "tmpdir prefix is invalid: %s" prefix;
  if invalid_affix suffix then Fmt.invalid_arg "tmpdir suffix is invalid: %s" suffix;
  let random_state = Domain.DLS.get prng_key in
  let dir = open_subtree ~sw dir in
  let rec try_to_mkdir retries =
    let rnd = (Random.State.bits random_state) land 0xFFFFFF in
    let name = Printf.sprintf "%s%06x%s" prefix rnd suffix in
    let path = dir / name in
    match mkdir ~perm path with
    | () -> path
    | exception Exn.Io (Fs.E (Already_exists _), _) when retries > 0 ->
      try_to_mkdir (retries - 1)
  in
  let path = try_to_mkdir 5 in
  (* Register the directory removal now, so it happens after the close from
     the [open_subtree] just below. *)
  if not keep then
    Switch.on_release sw (fun () -> rmdir path);
  let tmpdir = open_subtree ~sw path in
  if not keep then
    Switch.on_release sw (fun () ->
      (* Calling rmtree on tmpdir will result in unlinkat failures, so we first
         clear the directory using the FD and this will allow the previously
         installed [rmdir] to remove the now empty directory. *)
      let fpaths = read_dir tmpdir |> List.map ((/) tmpdir) in
      List.iter (rmtree ~missing_ok:true) fpaths);
  tmpdir
