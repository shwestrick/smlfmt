(** Copyright (c) 2020-2021 Sam Westrick
  *
  * See the file LICENSE for details.
  *)

structure FilePath :>
sig
  type filepath
  type t = filepath

  exception InvalidPathString of string

  (** path/to/file  ==>  ["path", "to", "file"] *)
  val toFields: filepath -> string list
  val fromFields: string list -> filepath

  (** The directory containing the given path, e.g.
    *    path/to/file    ==>    path/to
    *    file            ==>    .
    *    /file           ==>    /
    * The root directory is its own parent.
    *)
  val dirname: filepath -> filepath
  val basename: filepath -> filepath

  (** Eliminates redundant fields, e.g.
    *    ./path/./to/the/../file    ==>    path/to/file
    * An absolute path stays absolute: the parent of the root is the root, so
    *    /../path/to/file           ==>    /path/to/file
    * and a relative path keeps any leading `..`, e.g.
    *    path/../../file            ==>    ../file
    *)
  val normalize: filepath -> filepath

  (** Append filepaths. Doesn't normalize! *)
  val join: filepath * filepath -> filepath

  val fromUnixPath: string -> filepath
  val toUnixPath: filepath -> string
  val toHostPath: filepath -> string

  val isAbsolute: filepath -> bool

  val sameFile: filepath * filepath -> bool

  (** isPrefix (a, b): true iff a equals b, or b is inside the directory a.
    *
    * This is a comparison of the paths themselves; it doesn't consult the
    * file system. For the answer to be meaningful, both paths must be
    *   (1) normalized (see `normalize`), and
    *   (2) absolute.
    *
    * Relative paths can't be compared reliably, even when normalized. A
    * relative path might be compared against an absolute one (`lib` and
    * `/home/me/proj/lib` could be the same directory), and a normalized
    * relative path may still begin with `..` (`file.sml` is inside of `..`,
    * and `../../x` is not inside of `..`, but neither is apparent from the
    * paths alone). So, callers should first make relative paths absolute by
    * joining them onto the directory they are relative to.
    *)
  val isPrefix: filepath * filepath -> bool
end =
struct

  (** Path fields in reverse order *)
  type filepath = string list
  type t = filepath

  exception InvalidPathString of string
  exception EmptyPath

  fun toFields path = List.rev path
  fun fromFields fields =
    case fields of
      [] => raise EmptyPath
    | _ => List.rev fields

  fun dirname (fields: filepath) =
    case fields of
      [] => raise Fail "FilePath bug (dirname: empty path)"
    | [_] => ["."]
    (** The parent of a file in the root directory is the root, as is the
      * parent of the root itself. (Without this case we would produce the
      * path with the single field "", which is the empty string.)
      *)
    | [_, ""] => ["", ""]
    | _ :: rest => rest

  fun basename (fields: filepath) =
    case fields of
      [] => raise Fail "FilePath bug (basename: empty path)"
    | name :: _ => [name]

  fun normalize (path: filepath) =
    let
      (** An absolute path has the empty string as its first field. *)
      val (isAbs, fields) =
        case toFields path of
          "" :: rest => (true, rest)
        | fields => (false, fields)

      (** `kept` is the fields kept so far, in reverse order. *)
      fun add (field, kept) =
        case (field, kept) of
          (".", _) => kept
        (** an empty field comes from a repeated or trailing slash *)
        | ("", _) => kept
        | ("..", ".." :: _) => ".." :: kept
        | ("..", _ :: kept') => kept'
        (** The parent of the root is the root. But for a relative path,
          * we have to remember to go up.
          *)
        | ("..", []) => if isAbs then [] else [".."]
        | _ => field :: kept

      val kept = List.foldl add [] fields
    in
      case (isAbs, kept) of
        (true, []) => ["", ""]
      | (true, _) => kept @ [""]
      | (false, []) => ["."]
      | (false, _) => kept
    end

  fun sameFile (fp1, fp2) =
    Util.equalLists op= (normalize fp1, normalize fp2)

  fun isPrefix (a, b) =
    let
      fun loop ([], _) = true
        | loop (_, []) = false
        | loop (x :: xs, y :: ys) =
            x = y andalso loop (xs, ys)
    in
      case (List.rev a, List.rev b) of
      (** The root's final empty field isn't a directory component. *)
        (["", ""], "" :: _) => true
      (** The current directory contains relative paths that don't escape
        * through a leading parent component.
        *)
      | (["."], first :: _) => first <> "" andalso first <> ".."
      | fields => loop fields
    end

  fun join (fields1, fields2) = fields2 @ fields1

  fun fromUnixPath s =
    if String.size s = 0 then raise InvalidPathString s
    else List.rev (String.fields (fn c => c = #"/") s)

  fun toUnixPath s =
    String.concatWith "/" (List.rev s)

  (** The first field of an (absolute) Unix path is always the empty string.
    * So look at the last, because we represent path fields in reverse order.
    *)
  fun isAbsolute path = List.last path = ""

  fun toHostPath path =
    OS.Path.fromUnixPath (toUnixPath path)
end
