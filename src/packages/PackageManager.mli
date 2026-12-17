(* PackageManager.mli - Hosted package resolution and persistent response cache. *)
[@@@warning "-30"]

type config = {
  server : string;
  cachePath : string option;
  readsPath : string option;
}
type resolvedSource = { name : string; source : string }

type itemKind =
  | PackageType
  | PackageValue
  | PackageFunction
  | PackageTrait
  | PackageImpl

type locatedEntity = {
  kind : itemKind;
  hash : string;
  location : string;
  json : string;
}

type fetchResult = Found of string | Missing

val config :
  ?readsPath:string -> server:string -> cacheDirectory:string option -> unit -> config
val kindPath : itemKind -> string
val allKinds : itemKind list
val cacheRead : config -> string -> (fetchResult option, string) result
val cacheWrite : config -> string -> fetchResult -> (unit, string) result

val requestNetwork :
  PackageIO.client -> config -> string -> (fetchResult, string) result

val fetchByHash :
  PackageIO.client -> config -> string -> (fetchResult, string) result

val findByName :
  PackageIO.client -> config -> string -> (fetchResult, string) result

val parseHashJson : string -> (string, string) result
val locationName : Yojson.Raw.t -> (string, string) result
val resolvedName : Yojson.Raw.t -> (string, string) result
val renderType : Yojson.Raw.t -> (string, string) result
val renderLetPattern : Yojson.Raw.t -> (string, string) result
val renderMatchPattern : Yojson.Raw.t -> (string, string) result
val infixText : Yojson.Raw.t -> (string, string) result

val renderExpr :
  string list -> string -> Yojson.Raw.t -> (string, string) result

val parseLocatedEntity :
  itemKind -> string -> string -> (locatedEntity, string) result

val dependencyRefs : string -> ((string * string) list, string) result
val renderEntity : locatedEntity -> (resolvedSource, string) result
val candidatePrefixes : (string -> bool) -> string list -> string list

val resolveWritten :
  ?knownTraits:string list ->
  config ->
  NameResolution.resolutionEnvironment ->
  Validation.validatedSourceFile list ->
  (resolvedSource list, string) result

val entryFunction :
  config -> string -> ((string * string list * string) option, string) result

type root = Hash of string | Name of string

val callPath :
  config ->
  NameResolution.resolutionEnvironment ->
  root ->
  string ->
  (string * string) list option

(* The `Builtin.<name>` names a package can call, given the stdlib's fn and
   value names: the compiler's own `Builtin` module, plus each builtin that
   compiles to an operator or to a stdlib fn in [names]. Sorted, without the
   `Builtin.` prefix. *)
val hostedBuiltins : string list -> string list
