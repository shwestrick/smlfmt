(** Copyright (c) 2021-2023 Sam Westrick
  *
  * See the file LICENSE for details.
  *)

structure ParseAllSMLFromMLB:
sig

  type fileResult =
    { path: FilePath.t
    , allows: AstAllows.t
    , infdict: InfixDict.t
    , lexerOutput: Token.t Seq.t
    , parserOutput: Parser.parser_output
    }

  (** Take an .mlb source and fully parse all SML by loading all filepaths
    * recursively specified by the .mlb and parsing them, etc.
    *)
  val parse:
    { pathmap: MLtonPathMap.t
    , skipBasis: bool
    , additionalSkipPaths: FilePath.t Seq.t
    , allows: AstAllows.t
    }
    -> FilePath.t
    -> fileResult Seq.t
end =
struct

  structure VarKey =
  struct
    type t = MLBToken.t
    fun toString tok =
      Source.toString (MLBToken.getSource tok)
    fun compare (tok1, tok2) =
      String.compare (toString tok1, toString tok2)
  end

  structure FilePathKey =
  struct
    type t = FilePath.t
    fun compare (fp1, fp2) =
      String.compare (FilePath.toUnixPath fp1, FilePath.toUnixPath fp2)
  end

  structure VarDict = Dict(VarKey)
  structure FilePathDict = Dict(FilePathKey)

  (** For the purposes of parsing, we only need to remember infix definitions
    * across source files, together with the bases bound to basis identifiers
    * (`basis B = ...`), so that `open B` can bring fixities into scope.
    *
    * Explicit nonfix declarations are remembered in the InfixDict, so merging
    * a basis that sets an identifier nonfix overrides an earlier infix.
    *)
  datatype basis =
    Basis of {fixities: InfixDict.t, bases: basis VarDict.t}

  fun fixitiesOf (Basis {fixities, ...}) = fixities
  fun basesOf (Basis {bases, ...}) = bases

  val emptyBasis = Basis {fixities = InfixDict.empty, bases = VarDict.empty}
  val initialTopLevelBasis =
    Basis {fixities = InfixDict.initialTopLevel, bases = VarDict.empty}

  (** Definitions of b2 take precedence over b1. *)
  fun mergeBases (b1: basis, b2: basis) =
    Basis
      { fixities = InfixDict.merge (fixitiesOf b1, fixitiesOf b2)
      , bases = VarDict.unionWith #2 (basesOf b1, basesOf b2)
      }

  type context =
    { parents: FilePath.t list
    , dir: FilePath.t
    , allows: AstAllows.t
    (*, mlbs: basis FilePathDict.t
    , bases: basis VarDict.t *)
    }

  type mlb_cache = basis FilePathDict.t

  fun printErr m = TextIO.output (TextIO.stdErr, m)

  type fileResult =
    { path: FilePath.t
    , allows: AstAllows.t
    , infdict: InfixDict.t
    , lexerOutput: Token.t Seq.t
    , parserOutput: Parser.parser_output
    }

  (** when skipBasis = true, we ignore paths containing $(SML_LIB) *)
  fun parse {skipBasis, additionalSkipPaths, pathmap, allows = defaultAllows}
    mlbPath : fileResult Seq.t =
    let
      open MLBAst

      (** To decide whether or not a path is within a skipped path, both need
        * to be absolute (see FilePath.isPrefix). So, we interpret relative
        * paths as being relative to the current working directory. This is
        * only for the purpose of the comparison: elsewhere, paths are left
        * in terms of how the user wrote them.
        *)
      val cwd = FilePath.fromUnixPath
        (OS.Path.toUnixPath (OS.FileSys.getDir ()))

      fun makeAbsolute path =
        FilePath.normalize
          (if FilePath.isAbsolute path then path else FilePath.join (cwd, path))

      val skipAbsolute = Seq.map makeAbsolute additionalSkipPaths

      (** Resolve symlinks for comparison only. A skipped dependency needn't
        * exist: resolve its nearest accessible ancestor and retain the
        * remaining components. In the worst case that ancestor is the root,
        * which is its own parent, and then the path is left unchanged.
        *)
      fun resolvePath path =
        FilePath.normalize (FilePath.fromUnixPath (OS.Path.toUnixPath
          (OS.FileSys.fullPath (FilePath.toHostPath path))))
        handle OS.SysErr _ =>
          let
            val parent = FilePath.dirname path
          in
            if FilePath.sameFile (parent, path) then
              path
            else
              FilePath.normalize
                (FilePath.join (resolvePath parent, FilePath.basename path))
          end

      val skipResolved = Seq.map resolvePath skipAbsolute

      fun shouldSkip path =
        let
          val path = makeAbsolute path
        in
          Seq.exists (fn skipPath => FilePath.isPrefix (skipPath, path))
            skipAbsolute
          orelse
          (Seq.length skipResolved > 0
           andalso
           let
             val resolved = resolvePath path
           in
             Seq.exists (fn skipPath => FilePath.isPrefix (skipPath, resolved))
               skipResolved
           end)
        end

      type asts = fileResult list

      fun expandAndJoin relativeDir path =
        let
          val {result = path, used} = MLtonPathMap.expandPath pathmap path
        in
          (** Always normalize, so that there is exactly one way of writing
            * each path. We rely on this for the cache of .mlb files, for
            * detecting cycles, and for checking against the skipped paths.
            *)
          { used = used
          , result = FilePath.normalize
              (if FilePath.isAbsolute path then path
               else FilePath.join (relativeDir, path))
          }
        end


      fun fileErrorHandler (ctx: context) path token errorMessage =
        let
          val {result = path, ...} = expandAndJoin (#dir ctx) path
          val backtrace =
            "Included from: "
            ^
            String.concatWith " -> " (List.rev
              (List.map FilePath.toUnixPath (#parents ctx)))
        in
          ParserUtils.error
            { pos = MLBToken.getSource token
            , what = (errorMessage ^ ": " ^ FilePath.toUnixPath path)
            , explain = SOME backtrace
            }
        end


      fun unboundBasisError (ctx: context) basid =
        ParserUtils.error
          { pos = MLBToken.getSource basid
          , what = "Unbound basis identifier: " ^ VarKey.toString basid
          , explain = SOME
              ("In file: "
               ^
               (case #parents ctx of
                  p :: _ => FilePath.toUnixPath p
                | [] => "(unknown)"))
          }

      (** If the user asked us to skip an .mlb, then we don't know which basis
        * identifiers it would have bound. So, after skipping one, we have to
        * be lenient about basis identifiers that appear to be unbound.
        *)
      val skippedSomeMLB = ref false

      fun lookupBasis ctx (env: basis) basid =
        case VarDict.find (basesOf env) basid of
          SOME b => b
        | NONE =>
            if !skippedSomeMLB then emptyBasis else unboundBasisError ctx basid


      (** A path is within the libraries distributed with MLton if it mentions
        * the path variable SML_LIB. Usually we see this as one of the
        * variables used when expanding the path. But if SML_LIB isn't in the
        * path map (for example, if MLton isn't installed and so we couldn't
        * ask it for the path map) then it is left in the path unexpanded.
        *)
      fun isInSMLLib (path, used) =
        List.exists (fn k => k = "SML_LIB") used
        orelse
        List.exists (String.isSubstring "$(SML_LIB)") (FilePath.toFields path)


      (** We don't look inside of the libraries distributed with MLton, so we
        * need to know which of them export the standard top-level fixity
        * declarations (infix 7 * / div mod, etc). These are the ones that do,
        * all within $(SML_LIB)/basis/. Other libraries (for example
        * $(SML_LIB)/basis/mlton.mlb) do not export any fixities.
        *)
      val basisLibsWithTopLevelFixities =
        [ "basis.mlb"
        , "basis-1997.mlb"
        , "basis-2002.mlb"
        , "default.mlb"
        , "infixes.mlb"
        , "pervasive.mlb"
        ]

      fun exportsTopLevelFixities path =
        case List.rev (FilePath.toFields (FilePath.normalize path)) of
          name :: "basis" :: _ =>
            List.exists (fn n => n = name) basisLibsWithTopLevelFixities
        | _ => false


      (** Each of the functions below (doSML, doMLB, doBasdec, doBasexp) takes
        * an environment `env` and returns the basis **produced** by the
        * element, i.e., only its new definitions. The caller is responsible
        * for merging this into the environment. This makes scoping
        * (local-in-end, let-in-end, basis bindings) straightforward: to hide
        * something, just don't merge it.
        *)

      fun doSML (ctx: context) (env: basis, path, errFun) : basis * asts =
        let
          val {result = path, used} = expandAndJoin (#dir ctx) path
        in
          if skipBasis andalso isInSMLLib (path, used) then
            ( printErr ("skipping " ^ FilePath.toUnixPath path ^ "\n")
            ; printErr ("(basis files are skipped)\n")
            ; (emptyBasis, [])
            )
          else if shouldSkip path then
            ( printErr ("skipping " ^ FilePath.toUnixPath path ^ "\n")
            ; printErr ("(within a requested skipped path)\n")
            ; (emptyBasis, [])
            )
          else
            let
              val _ = printErr ("loading  " ^ FilePath.toUnixPath path ^ "\n")
              val src = Source.loadFromFile path
                        handle OS.SysErr (msg, _) => errFun msg

              val allTokens = Lexer.tokens (#allows ctx) src

              (** Parse in a fresh scope, so that afterwards we can pop it to
                * recover exactly the fixities declared by this file.
                *)
              val (infdict, ast) =
                Parser.parseWithInfdict (#allows ctx)
                  (InfixDict.newScope (fixitiesOf env)) allTokens
              val {popped = newFixities, ...} = InfixDict.popScope infdict

              val result =
                { path = path
                , allows = #allows ctx
                , infdict = fixitiesOf env
                , lexerOutput = allTokens
                , parserOutput = ast
                }
            in
              (Basis {fixities = newFixities, bases = VarDict.empty}, [result])
            end
        end


      (** The contents of an .mlb are always elaborated in the empty
        * environment, so there is no `env` argument here.
        *)
      fun doMLB (ctx: context) (mlbCache, path, errFun) :
        mlb_cache * basis * asts =
        let
          val {result = path, used} = expandAndJoin (#dir ctx) path
        in
          if
            skipBasis andalso isInSMLLib (path, used)
          then
            ( printErr ("skipping " ^ FilePath.toUnixPath path ^ "\n")
            ; printErr ("(basis files are skipped)\n")
            ; ( mlbCache
              , if exportsTopLevelFixities path then initialTopLevelBasis
                else emptyBasis
              , []
              )
            )
          else if
            shouldSkip path
          then
            ( printErr ("skipping " ^ FilePath.toUnixPath path ^ "\n")
            ; printErr ("(within a requested skipped path)\n")
            ; skippedSomeMLB := true
            ; (mlbCache, emptyBasis, [])
            )
          else if
            FilePathDict.contains mlbCache path
          then
            (mlbCache, FilePathDict.lookup mlbCache path, [])
          else if
            List.exists (fn p => FilePathKey.compare (p, path) = EQUAL)
              (#parents ctx)
          then
            (** this file is still in the middle of being loaded *)
            ( errFun "Basis forms a cycle"
            ; raise Fail "ParseAllSMLFromMLB bug: errFun should not return"
            )
          else
            let
              val _ = printErr ("loading  " ^ FilePath.toUnixPath path ^ "\n")
              val mlbSrc = Source.loadFromFile path
                           handle OS.SysErr (msg, _) => errFun msg

              val Ast basdec = MLBParser.parse mlbSrc

              val ctx' =
                { parents = path :: #parents ctx
                , dir = FilePath.dirname path
                , allows = defaultAllows
                }

              val (mlbCache, b, a) =
                doBasdec ctx' (mlbCache, emptyBasis, basdec)
            in
              (FilePathDict.insert mlbCache (path, b), b, a)
            end
        end


      and doBasdec (ctx: context)
        (mlbCache: mlb_cache, env: basis, basdec: MLBAst.basdec) :
        (mlb_cache * basis * asts) =
        case basdec of
          DecPathMLB {path, token} =>
            doMLB ctx (mlbCache, path, fileErrorHandler ctx path token)

        | DecPathSML {path, token} =>
            let
              val (new, asts) = doSML ctx
                (env, path, fileErrorHandler ctx path token)
            in
              (mlbCache, new, asts)
            end

        | DecMultiple {elems, ...} =>
            let
              (** each element sees the definitions of the previous ones *)
              fun doElem ((mlbCache, new, asts), basdec) =
                let
                  val (mlbCache, new', asts') = doBasdec ctx
                    (mlbCache, mergeBases (env, new), basdec)
                in
                  (mlbCache, mergeBases (new, new'), asts' @ asts)
                end
            in
              Seq.iterate doElem (mlbCache, emptyBasis, []) elems
            end

        | DecBasis {elems, ...} =>
            let
              (** `basis A = ... and B = ...` is simultaneous: every basexp is
                * elaborated in the original environment. The only thing
                * produced is the bindings themselves; in particular, fixities
                * inside are not visible until the basis is opened.
                *)
              fun doElem ((mlbCache, bindings, asts), {basid, eq = _, basexp}) =
                let
                  val (mlbCache, b, asts') =
                    doBasexp ctx (mlbCache, env, basexp)
                in
                  (mlbCache, VarDict.insert bindings (basid, b), asts' @ asts)
                end

              val (mlbCache, bindings, asts) =
                Seq.iterate doElem (mlbCache, VarDict.empty, []) elems
            in
              ( mlbCache
              , Basis {fixities = InfixDict.empty, bases = bindings}
              , asts
              )
            end

        | DecOpen {elems, ...} =>
            let
              val new =
                Seq.iterate
                  (fn (new, basid) =>
                     mergeBases (new, lookupBasis ctx env basid)) emptyBasis
                  elems
            in
              (mlbCache, new, [])
            end

        | DecLocalInEnd {basdec1, basdec2, ...} =>
            let
              (** basdec1 is visible within basdec2, but only the definitions
                * of basdec2 are produced.
                *)
              val (mlbCache, new1, asts1) =
                doBasdec ctx (mlbCache, env, basdec1)
              val (mlbCache, new2, asts2) = doBasdec ctx
                (mlbCache, mergeBases (env, new1), basdec2)
            in
              (mlbCache, new2, asts2 @ asts1)
            end

        | DecAnn {basdec, annotations, ...} =>
            let
              val ctx' =
                { parents = #parents ctx
                , dir = #dir ctx
                , allows =
                    ParseAnnotations.modifyAllows (#allows ctx) annotations
                }
            in
              doBasdec ctx' (mlbCache, env, basdec)
            end

        (** structure/signature/functor bindings, prims, and empty decs have
          * no impact on parsing.
          *)
        | _ => (mlbCache, emptyBasis, [])


      and doBasexp ctx (mlbCache, env, basexp) : mlb_cache * basis * asts =
        case basexp of
          BasEnd {basdec, ...} => doBasdec ctx (mlbCache, env, basdec)

        | Ident basid => (mlbCache, lookupBasis ctx env basid, [])

        | LetInEnd {basdec, basexp, ...} =>
            let
              val (mlbCache, new1, asts1) = doBasdec ctx (mlbCache, env, basdec)
              val (mlbCache, new2, asts2) = doBasexp ctx
                (mlbCache, mergeBases (env, new1), basexp)
            in
              (mlbCache, new2, asts2 @ asts1)
            end


      fun topLevelError msg =
        raise Error.Error
          { header = "FILE ERROR"
          , content =
              [Error.Paragraph (msg ^ ": " ^ FilePath.toUnixPath mlbPath)]
          }

      val emptyCache = FilePathDict.empty

      val (_, _, asts) =
        doMLB
          { parents = []
          , dir = FilePath.fromUnixPath "."
          , allows = defaultAllows
          } (emptyCache, mlbPath, topLevelError)
    in
      Seq.fromRevList asts
    end

end
