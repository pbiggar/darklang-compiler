#!/usr/bin/env python3
"""Hosted package bodies in the interpreter's current ProgramTypes JSON render faithfully."""
import http.server
import json
import os
from pathlib import Path
import subprocess
import sys
import tempfile
import threading
import darkc_cache


def location(name):
    owner, *parts = name.split(".")
    return dict(owner=owner, modules=parts[:-1], name=parts[-1])


def infix(operation, left, right):
    # Current and pinned interpreters both serialize the trait-implementation choice.
    return {"EInfix": [1, {"InfixFnCall": [{operation: []}]}, left, right, {"Unknown": []}]}


def fn(name, parameters, result, body):
    return name, dict(typeParams=[], bounds=[], returnType=result, body=body,
                      parameters=[dict(name=p, typ=t) for p, t in parameters])


INT64 = {"TInt64": []}
ARG0 = {"EArg": [2, 0]}

TYPES = {}
ENTITIES = {
    # (2 ** x) + (5 ^ 1) + (1 << 3): power must not render as `^`, which is xor.
    "operators-hash": fn("Hosted.operators", [("x", INT64)], INT64,
        infix("ArithmeticPlus",
              infix("ArithmeticPlus", infix("ArithmeticPower", {"EInt64": [3, 2]}, ARG0),
                    infix("BitwiseXor", {"EInt64": [4, 5]}, {"EInt64": [5, 1]})),
              infix("ShiftLeft", {"EInt64": [6, 1]}, {"EInt64": [7, 3]}))),
    "pipe-hash": fn("Hosted.pipePlus", [("x", INT64)], INT64,
        {"EPipe": [1, ARG0, [{"EPipeInfix": [2, {"InfixFnCall": [{"ArithmeticPlus": []}]},
                                             {"EInt64": [3, 1]}, {"Unknown": []}]}]]}),
    "bigint-hash": fn("Hosted.doubleBig", [("x", {"TBigInt": []})], {"TBigInt": []},
        infix("ArithmeticMultiply", ARG0, {"EBigInt": [3, 2]})),
    "float-hash": fn("Hosted.isHalf", [("x", {"TFloat64": []})], {"TBool": []},
        {"EMatch": [1, ARG0, [
            dict(pat={"MPFloat64": [2, {"Positive": []}, "0", "5"]}, whenCondition=None,
                 rhs={"EBool": [3, True]}),
            dict(pat={"MPVariable": [4, "_other"]}, whenCondition=None,
                 rhs={"EBool": [5, False]})]]}),
    "bytes-hash": fn("Hosted.sameBytes", [("b", {"TBytes": []})], {"TBytes": []}, ARG0),
    # A pattern case this compiler does not read names itself.
    "unknown-pattern-hash": fn("Hosted.unknownPattern", [("x", INT64)], INT64,
        {"EMatch": [1, ARG0, [dict(pat={"MPFuture": [2]},
                                   whenCondition=None, rhs={"EInt64": [4, 1]})]]}),
    "decimal-hash": fn("Hosted.price", [("x", INT64)], {"TDecimal": []}, {"EDecimal": [1, 19.99]}),
}


def nested_adds(count):
    # Each call level costs three JSON levels ({"EApply": [... [args]]}), so
    # 180 nested calls, which the parser accepts, pass the old 512 bound.
    add = {"EFnName": [1, dict(originalName=["Stdlib", "Int64", "add"],
                                 resolved={"Error": ["unresolved"]}), []]}
    body = ARG0
    for _ in range(count):
        body = {"EApply": [2, add, [], [body, {"EInt64": [3, 1]}]]}
    return body


def builtin(name, *args):
    callee = {"EFnName": [1, dict(originalName=["Builtin", name], resolved={"Ok": [dict(
        name={"Builtin": [dict(name=name, version=0)]}, location=None)]}), []]}
    return {"EApply": [2, callee, [], list(args)]}


# BigInt's impls call the shared operator builtins, as the integers' do.
ENTITIES["builtin-ops-hash"] = fn("Hosted.builtinOps", [("x", {"TBigInt": []})], {"TBool": []},
    builtin("lessThan", builtin("subtract", ARG0, {"EBigInt": [3, 1]}),
            builtin("negate", {"EBigInt": [4, -50]})))


# -(x - 1) * 3 < x % 4, through the polymorphic operator builtins.
ENTITIES["builtin-poly-hash"] = fn("Hosted.builtinPoly", [("x", INT64)], {"TBool": []},
    builtin("lessThan", builtin("multiply", builtin("negate", builtin("subtract", ARG0, {"EInt64": [3, 1]})),
                                {"EInt64": [4, 3]}), builtin("modulo", ARG0, {"EInt64": [5, 4]})))


# A `Builtin.negate` the interpreter saved resolved to the Negate trait's method,
# and (x & 12) | (x ^ 3) << 1 >> 1 through the polymorphic bitwise builtins.
NEGATE_AS_TRAIT = {"EFnName": [1, dict(originalName=["Builtin", "negate"],
    resolved={"Ok": [dict(location=dict(owner="Darklang", modules=["Stdlib"], name="Negate"),
        name={"TraitMethod": [dict(method_="negate", trait_={"Hash": ["negate-trait-hash"]},
                                   implFn={"Chosen": [dict(location=None,
                                                           name={"Hash": ["builtin-bitwise-hash"]})]})]})]}), []]}
ENTITIES["builtin-bitwise-hash"] = fn("Hosted.builtinBitwise", [("x", INT64)], {"TInt64": []},
    {"EApply": [2, NEGATE_AS_TRAIT, [], [builtin("bitwiseOr", builtin("bitwiseAnd", ARG0, {"EInt64": [3, 12]}),
        builtin("shiftRight", builtin("shiftLeft", builtin("bitwiseXor", ARG0, {"EInt64": [4, 3]}),
                                      {"EInt64": [5, 1]}), {"EInt64": [6, 1]}))]]})


# (2 ** x) / 100 % 10, through the Power, Divide and Modulo builtins and Int64's Display.
ENTITIES["builtin-more-hash"] = fn("Hosted.builtinMore", [("x", INT64)], {"TString": []},
    builtin("int64ToString", builtin("modulo", builtin("divide",
        builtin("power", {"EInt64": [3, 2]}, ARG0), {"EInt64": [4, 100]}), {"EInt64": [5, 10]})))


# A trait call saved by the interpreter resolves to the trait's location.
TO_STRING = {"EFnName": [1, dict(originalName=["Darklang", "Stdlib", "Display", "display"],
    resolved={"Ok": [dict(location=dict(owner="Darklang", modules=["Stdlib"], name="Display"),
        name={"TraitMethod": [dict(method_="display", trait_={"Hash": ["display-hash"]},
                                   implFn={"Unknown": []})]})]}), []]}
ENTITIES["trait-call-hash"] = fn("Hosted.describeNumber", [("x", INT64)], {"TString": []},
    {"EApply": [2, TO_STRING, [], [ARG0]]})


# Builtins that are a pinned library fn under another name.
ENTITIES["builtin-renamed-hash"] = fn("Hosted.renamedBuiltins", [("x", INT64)], {"TBool": []},
    builtin("dictContainsKey", {"EDict": [1, [[{"EString": [2, [{"StringText": ["a"]}]]}, ARG0]]]},
            {"EString": [3, [{"StringText": ["a"]}]]}))


# `Builtin.<module><Fn>` is the module's fn: stringTrim, stringToUppercase.
ENTITIES["module-builtins-hash"] = fn("Hosted.moduleBuiltins", [("x", INT64)], {"TString": []},
    builtin("stringToUppercase", builtin("stringTrim", {"EString": [1, [{"StringText": ["  ab "]}]]})))


# A hosted fn calling the interpreter's own `__` helper, which `__` names in
# user code may not reach directly.
HELPER_NAME = dict(originalName=["Hosted", "__helper"], resolved={"Ok": [dict(
    name={"Package": [{"Hash": ["helper-hash"]}]},
    location=dict(owner="Hosted", modules=[], name="__helper"))]})
# An internal record type, `__Box`, built and read by a hosted fn.
BOX_NAME = dict(originalName=["Hosted", "__Box"], resolved={"Ok": [dict(
    name={"Package": [{"Hash": ["box-type-hash"]}]},
    location=dict(owner="Hosted", modules=[], name="__Box"))]})
TYPES["box-type-hash"] = ("Hosted.__Box", dict(hash={"Hash": ["box-type-hash"]}, description="",
    deprecated={"NotDeprecated": []}, declaration=dict(typeParams=[], definition={"Record": [[
        dict(name="value", typ=INT64, description="")]]})))
ENTITIES["box-hash"] = fn("Hosted.boxed", [("x", INT64)], INT64,
    {"ERecordFieldAccess": [1, {"ERecord": [2, BOX_NAME, [], [["value", ARG0]]]}, "value"]})
# Recursive through `self`, which names the helper the way its declaration does:
# if x <= 0 then 1 else self(x - 1) + 1.
ENTITIES["helper-hash"] = fn("Hosted.__helper", [("x", INT64)], INT64,
    {"EIf": [6, infix("ComparisonLessThanOrEqual", ARG0, {"EInt64": [3, 0]}), {"EInt64": [4, 1]},
             infix("ArithmeticPlus",
                             {"EApply": [7, {"ESelf": [8]}, [], [infix("ArithmeticMinus", ARG0, {"EInt64": [9, 1]})]]},
                             {"EInt64": [5, 1]})]})
ENTITIES["uses-helper-hash"] = fn("Hosted.usesHelper", [("x", INT64)], INT64,
    {"EApply": [2, {"EFnName": [1, HELPER_NAME, []]}, [], [ARG0]]})
ENTITIES["braces-hash"] = fn("Hosted.braces", [("x", INT64)], {"TString": []},
    {"EString": [1, [{"StringText": ["a{b}c"]}]]})
# An uncalled fn with type args is the fn as a value (darklang/dark@b928144):
# EFnName's fourth field.
MAP_VALUE = {"EFnName": [1, dict(originalName=["Stdlib", "List", "map"],
    resolved={"Error": ["unresolved"]}), [], [INT64, INT64]]}
ENTITIES["fn-value-hash"] = fn("Hosted.mapWithValue", [("x", INT64)], {"TList": [INT64]},
    {"ELet": [2, {"LPVariable": [3, "m"]}, MAP_VALUE,
        {"EApply": [4, {"EVariable": [5, "m"]}, [], [
            {"EList": [6, [ARG0, {"EInt64": [7, 2]}]]},
            {"ELambda": [8, [{"LPVariable": [9, "v"]}], infix("ArithmeticMultiply", {"EVariable": [10, "v"]}, {"EInt64": [11, 10]})]}]]}]})
# A hosted List.length call answers an Int64, as the compiler's List.length does.
LENGTH = dict(originalName=["Stdlib", "List", "length"], resolved={"Ok": [dict(
    name={"Package": [{"Hash": ["length-hash"]}]},
    location=dict(owner="Darklang", modules=["Stdlib", "List"], name="length"))]})
ENTITIES["counts-hash"] = fn("Hosted.counts", [("x", INT64)], INT64,
    infix("ArithmeticPlus",
          {"EApply": [1, {"EFnName": [2, LENGTH, [], []]}, [], [{"EList": [3, [ARG0, ARG0]]}]]},
          {"EPipe": [4, {"EList": [5, [ARG0]]}, [{"EPipeFnCall": [6, LENGTH, [], [], []]}]]}))
# A hosted String.slice call passes Int64 indexes, as the compiler's String.slice takes:
# slice "abcdef" 1 5 |> Result.withDefault "" |> slice 1 x |> Result.withDefault "".
SLICE = dict(originalName=["Stdlib", "String", "slice"], resolved={"Ok": [dict(
    name={"Package": [{"Hash": ["slice-hash"]}]},
    location=dict(owner="Darklang", modules=["Stdlib", "String"], name="slice"))]})
RESULT_DEFAULT = dict(originalName=["Stdlib", "Result", "withDefault"], resolved={"Ok": [dict(
    name={"Package": [{"Hash": ["result-with-default-hash"]}]},
    location=dict(owner="Darklang", modules=["Stdlib", "Result"], name="withDefault"))]})
EMPTY = {"EString": [9, [{"StringText": [""]}]]}
ENTITIES["slices-hash"] = fn("Hosted.slices", [("x", INT64)], {"TString": []},
    {"EPipe": [1, {"EApply": [2, {"EFnName": [3, SLICE, [], []]}, [],
        [{"EString": [4, [{"StringText": ["abcdef"]}]]}, {"EInt64": [5, 1]}, {"EInt64": [6, 5]}]]},
        [{"EPipeFnCall": [10, RESULT_DEFAULT, [], [EMPTY], []]},
         {"EPipeFnCall": [7, SLICE, [], [{"EInt64": [8, 1]}, ARG0], []]},
         {"EPipeFnCall": [11, RESULT_DEFAULT, [], [EMPTY], []]}]]})
# String.indexOf answers Option<Int64> here and Option<Int> in the compiler; a
# piped DateTime.fromSeconds takes its Int64 as the piped value:
# (indexOf "abcdef" "d" |> withDefault 0) + toSeconds (x |> fromSeconds).
def stdlib(modules, name, hash_):
    return dict(originalName=["Stdlib"] + modules + [name], resolved={"Ok": [dict(
        name={"Package": [{"Hash": [hash_]}]},
        location=dict(owner="Darklang", modules=["Stdlib"] + modules, name=name))]})
INDEX_OF = stdlib(["String"], "indexOf", "index-of-hash")
WITH_DEFAULT = stdlib(["Option"], "withDefault", "with-default-hash")
FROM_SECONDS = stdlib(["DateTime"], "fromSeconds", "from-seconds-hash")
TO_SECONDS = stdlib(["DateTime"], "toSeconds", "to-seconds-hash")
ENTITIES["conversions-hash"] = fn("Hosted.conversions", [("x", INT64)], INT64,
    infix("ArithmeticPlus",
        {"EPipe": [1, {"EApply": [2, {"EFnName": [3, INDEX_OF, [], []]}, [],
            [{"EString": [4, [{"StringText": ["abcdef"]}]]}, {"EString": [5, [{"StringText": ["d"]}]]}]]},
            [{"EPipeFnCall": [6, WITH_DEFAULT, [], [{"EInt64": [7, 0]}], []]}]]},
        {"EApply": [8, {"EFnName": [9, TO_SECONDS, [], []]}, [],
            [{"EPipe": [10, ARG0, [{"EPipeFnCall": [11, FROM_SECONDS, [], [], []]}]]}]]}))
# The interpreter's Dict.fromList keeps the last of a repeated key:
# Dict.size (Dict.fromList [(1, x); (1, x)]) is 1.
FROM_LIST = stdlib(["Dict"], "fromList", "from-list-hash")
DICT_SIZE = stdlib(["Dict"], "size", "dict-size-hash")
ENTITIES["dict-last-hash"] = fn("Hosted.dictLast", [("x", INT64)], INT64,
    {"EApply": [1, {"EFnName": [2, DICT_SIZE, [], []]}, [], [
        {"EApply": [3, {"EFnName": [4, FROM_LIST, [], []]}, [], [{"EList": [5, [
            {"ETuple": [6, {"EInt64": [7, 1]}, ARG0, []]},
            {"ETuple": [8, {"EInt64": [9, 1]}, ARG0, []]}]]}]]}]]})
# A record field named by a keyword: (Tagged { type = x }).type.
TAGGED_NAME = dict(originalName=["Hosted", "Tagged"], resolved={"Ok": [dict(
    name={"Package": [{"Hash": ["tagged-type-hash"]}]},
    location=dict(owner="Hosted", modules=[], name="Tagged"))]})
TYPES["tagged-type-hash"] = ("Hosted.Tagged", dict(hash={"Hash": ["tagged-type-hash"]}, description="",
    deprecated={"NotDeprecated": []}, declaration=dict(typeParams=[], definition={"Record": [[
        dict(name="type", typ=INT64, description="")]]})))
ENTITIES["tagged-hash"] = fn("Hosted.tagged", [("x", INT64)], INT64,
    {"ERecordFieldAccess": [1, {"ERecord": [2, TAGGED_NAME, [], [["type", ARG0]]]}, "type"]})
# A record pattern, on a keyword field:
# match Tagged { type = x } with | { type = 5L } -> 1L | { type = t } -> t
ENTITIES["record-pattern-hash"] = fn("Hosted.recordPattern", [("x", INT64)], INT64,
    {"EMatch": [1, {"ERecord": [2, TAGGED_NAME, [], [["type", ARG0]]]}, [
        dict(pat={"MPRecord": [3, [["type", {"MPInt64": [4, 5]}]]]}, whenCondition=None,
             rhs={"EInt64": [5, 1]}),
        dict(pat={"MPRecord": [6, [["type", {"MPVariable": [7, "t"]}]]]}, whenCondition=None,
             rhs={"EVariable": [8, "t"]})]]})
# `as` inside other patterns, refutable and not, with and without a guard:
# match (x, 1) with | (5 as five, n) -> five * 10 + n
#                   | ((a as b), _) when b > 5 -> a + b | _ -> 0
def case(pat, rhs, guard=None):
    return dict(pat=pat, rhs=rhs, whenCondition=guard if guard else None)
VAR = lambda name: {"EVariable": [1, name]}
ENTITIES["as-hash"] = fn("Hosted.asPatterns", [("x", INT64)], INT64,
    {"EMatch": [1, {"ETuple": [2, ARG0, {"EInt64": [3, 1]}, []]}, [
        case({"MPTuple": [4, {"MPAs": [5, {"MPInt64": [6, 5]}, "five"]}, {"MPVariable": [7, "n"]}, []]},
             infix("ArithmeticPlus", infix("ArithmeticMultiply", VAR("five"), {"EInt64": [8, 10]}), VAR("n"))),
        case({"MPTuple": [9, {"MPAs": [10, {"MPVariable": [11, "a"]}, "b"]}, {"MPVariable": [12, "_"]}, []]},
             infix("ArithmeticPlus", VAR("a"), VAR("b")),
             infix("ComparisonGreaterThan", VAR("b"), {"EInt64": [13, 5]})),
        case({"MPVariable": [14, "_"]}, {"EInt64": [15, 0]})]]})
# An `as` around a whole list pattern keeps the match exhaustive:
# match x with | [] -> 0 | (h :: _) as all -> h + List.length all
ENTITIES["list-as-hash"] = fn("Hosted.headPlusLength", [("x", {"TList": [INT64]})], INT64,
    {"EMatch": [1, ARG0, [
        case({"MPList": [2, []]}, {"EInt64": [3, 0]}),
        case({"MPAs": [4, {"MPListCons": [5, {"MPVariable": [6, "h"]}, {"MPVariable": [7, "_"]}]}, "all"]},
             infix("ArithmeticPlus", VAR("h"),
                   {"EApply": [8, {"EFnName": [9, LENGTH, [], []]}, [], [VAR("all")]]}))]]})
# A function type inside a tuple type stays one element:
# let applyPair (p: (Int64 * (Int64 -> Int64))) = let (a, f) = p in f a
ENTITIES["fn-tuple-hash"] = fn("Hosted.applyPair",
    [("p", {"TTuple": [INT64, {"TFn": [[INT64], INT64]}, []]})], INT64,
    {"ELet": [1, {"LPTuple": [2, {"LPVariable": [3, "a"]}, {"LPVariable": [4, "f"]}, []]}, ARG0,
        {"EApply": [5, VAR("f"), [], [VAR("a")]]}]})
# Char literals with a backslash, newline or tab, in a pattern and as a value.
CHAR = {"TChar": []}
ENTITIES["char-kind-hash"] = fn("Hosted.charKind", [("c", CHAR)], {"TString": []},
    {"EMatch": [1, ARG0, [
        case({"MPChar": [2, "\\"]}, {"EString": [3, [{"StringText": ["backslash"]}]]}),
        case({"MPChar": [4, "\n"]}, {"EString": [5, [{"StringText": ["newline"]}]]}),
        case({"MPChar": [6, "'"]}, {"EString": [7, [{"StringText": ["quote"]}]]}),
        case({"MPVariable": [8, "_"]}, {"EString": [9, [{"StringText": ["other"]}]]})]]})
ENTITIES["tab-char-hash"] = fn("Hosted.tabChar", [("x", INT64)], CHAR, {"EChar": [1, "\t"]})
# Equal type declarations share a hash: the server answers the hash with
# Hosted.First, while this fn names it Hosted.Second.
SECOND_NAME = dict(originalName=["Hosted", "Second"], resolved={"Ok": [dict(
    name={"Package": [{"Hash": ["shared-type-hash"]}]},
    location=dict(owner="Hosted", modules=[], name="Second"))]})
TYPES["shared-type-hash"] = ("Hosted.First", dict(hash={"Hash": ["shared-type-hash"]}, description="",
    deprecated={"NotDeprecated": []}, declaration=dict(typeParams=[], definition={"Record": [[
        dict(name="width", typ=INT64, description="")]]})))
ENTITIES["second-name-hash"] = fn("Hosted.secondName", [("x", INT64)], INT64,
    {"ERecordFieldAccess": [1, {"ERecord": [2, SECOND_NAME, [], [["width", ARG0]]]}, "width"]})
# A hosted record as a dictionary key: Dict.size (Dict.fromList [(Tagged { type = x }, true)]).
ENTITIES["record-key-hash"] = fn("Hosted.recordKey", [("x", INT64)], INT64,
    {"EApply": [1, {"EFnName": [2, DICT_SIZE, [], []]}, [], [
        {"EApply": [3, {"EFnName": [4, FROM_LIST, [], []]}, [], [{"EList": [5, [
            {"ETuple": [6, {"ERecord": [7, TAGGED_NAME, [], [["type", ARG0]]]}, {"EBool": [8, True]}, []]}]]}]]}]]})
# Builtin.bytesLength answers an Int64; the compiler's Blob.length an Int.
ENTITIES["bytes-length-hash"] = fn("Hosted.bytesLen", [("b", {"TBytes": []})], INT64,
    builtin("bytesLength", ARG0))
# An uncalled builtin, as in `val empty = Builtin.bytesEmpty`, is the same
# library item as a call: Builtin.bytesLength(Builtin.bytesEmpty).
BYTES_EMPTY = {"EValue": [1, dict(originalName=["Builtin", "bytesEmpty"], resolved={"Ok": [dict(
    name={"Builtin": [dict(name="bytesEmpty", version=0)]}, location=None)]})]}
ENTITIES["bytes-empty-hash"] = fn("Hosted.emptyBytesLen", [("x", INT64)], INT64,
    builtin("bytesLength", BYTES_EMPTY))
# `val keywords = Builtin.parserKeywords` is the interpreter lexer's reserved words.
KEYWORDS = {"EValue": [1, dict(originalName=["Builtin", "parserKeywords"], resolved={"Ok": [dict(
    name={"Builtin": [dict(name="parserKeywords", version=0)]}, location=None)]})]}
ENTITIES["keywords-hash"] = fn("Hosted.keywords", [("x", INT64)], {"TList": [{"TString": []}]}, KEYWORDS)
# A capitalized type parameter, as in `impl Display for Result<'Ok, 'Err>`.
ENTITIES["capital-param-hash"] = ("Hosted.firstOk", dict(typeParams=["Ok"], bounds=[],
    returnType={"TVariable": ["Ok"]}, body=ARG0,
    parameters=[dict(name="value", typ={"TVariable": ["Ok"]})]))
# Int16 literals stay Int16 where a bare integer is an Int64.
ENTITIES["int16-hash"] = fn("Hosted.int16Zero", [("x", INT64)], {"TInt16": []},
    {"EMatch": [1, {"EInt16": [2, 0]}, [
        dict(pat={"MPInt16": [3, 0]}, whenCondition=None, rhs={"EInt16": [4, -7]}),
        dict(pat={"MPVariable": [5, "_other"]}, whenCondition=None, rhs={"EInt16": [6, 1]})]]})
# Equal fns share a hash: the entity arrives as Hosted.A.first, and a caller
# names it Hosted.B.second.
ENTITIES["shared-fn-hash"] = fn("Hosted.A.first", [("x", INT64)], INT64, ARG0)
ENTITIES["calls-shared-hash"] = fn("Hosted.callsShared", [("x", INT64)], INT64,
    {"EApply": [2, {"EFnName": [1, dict(originalName=["Hosted", "B", "second"], resolved={"Ok": [dict(
        name={"Package": [{"Hash": ["shared-fn-hash"]}]},
        location=dict(owner="Hosted", modules=["B"], name="second"))]}), []]}, [], [ARG0]]})
# The server finds Hosted.B.second by name, and answers with the fn at Hosted.A.first.
FIND_ALSO = {"Hosted.B.second": "shared-fn-hash"}
# Equal vals share a hash too: the val arrives as Hosted.A.firstIds, and a
# caller names it Hosted.B.secondIds.
VALUES = {"shared-val-hash": ("Hosted.A.firstIds", dict(description="",
    body={"EList": [1, [{"EInt64": [2, 1]}, {"EInt64": [3, 2]}]]}))}
FIND_ALSO_VALUES = {"Hosted.B.secondIds": "shared-val-hash"}
ENTITIES["reads-shared-val-hash"] = fn("Hosted.readsShared", [("x", INT64)], {"TList": [INT64]},
    {"EValue": [1, dict(originalName=["Hosted", "B", "secondIds"], resolved={"Ok": [dict(
        name={"Package": [{"Hash": ["shared-val-hash"]}]},
        location=dict(owner="Hosted", modules=["B"], name="secondIds"))]})]})
# The compiler's Tui.Text.clipToWidth takes an Int64 width, as the interpreter's does.
CLIP = {"EFnName": [1, dict(originalName=["Stdlib", "Cli", "Tui", "Text", "clipToWidth"], resolved={"Ok": [dict(
    name={"Package": [{"Hash": ["clip-hash"]}]},
    location=dict(owner="Darklang", modules=["Stdlib", "Cli", "Tui", "Text"], name="clipToWidth"))]}), []]}
ENTITIES["clip-caller-hash"] = fn("Hosted.clipped", [("x", INT64)], {"TString": []},
    {"EApply": [2, CLIP, [], [{"EString": [3, [{"StringText": ["abcdef"]}]]}, ARG0]]})
# The compiler's syscallClose answers an Int errno; the interpreter's, an Int64.
ENTITIES["close-bad-hash"] = fn("Hosted.closeBad", [("x", INT64)], INT64,
    {"EMatch": [1, builtin("syscallClose", {"EBigInt": [2, -1]}), [
        dict(pat={"MPEnum": [3, "Error", [{"MPVariable": [4, "e"]}]]}, whenCondition=None,
             rhs={"EVariable": [5, "e"]}),
        dict(pat={"MPVariable": [6, "_other"]}, whenCondition=None, rhs={"EInt64": [7, 0]})]]})
# A builtin whose arguments convert, passed as a value: it converts as a call would.
NANOSLEEP = {"EFnName": [1, dict(originalName=["Builtin", "syscallNanosleep"], resolved={"Ok": [dict(
    name={"Builtin": [dict(name="syscallNanosleep", version=0)]}, location=None)]}), [], []]}
ENTITIES["sleep-value-hash"] = fn("Hosted.sleepZero", [("x", INT64)], INT64,
    {"EApply": [2, {"ELambda": [3, [{"LPVariable": [4, "f"]}],
        {"ELet": [5, {"LPTuple": [6, {"LPVariable": [7, "rc"]}, {"LPWildcard": [8]}, []]},
            {"EApply": [9, {"EVariable": [10, "f"]}, [], [{"EInt64": [11, 0]}, {"EInt64": [12, 0]}]]},
            {"EVariable": [13, "rc"]}]}]}, [], [NANOSLEEP]]})
# `Builtin.power` on Int128 goes through the compiler's Power implementation.
ENTITIES["int128-power-hash"] = fn("Hosted.int128Power", [("x", {"TInt128": []})], {"TInt128": []},
    builtin("power", ARG0, {"EInt128": [3, 3]}))


ENTITIES["deep-hash"] = fn("Hosted.deepAdds", [("x", INT64)], INT64, nested_adds(180))


def else_if_chain(count):
    # if x == 0 then 0 else if x == 1 then 10 ... else -1, as Posix.__fromErrno
    # writes its 130 errnos: deeper than the parser's limit as nested parentheses.
    body = {"EInt64": [1, -1]}
    for index in reversed(range(count)):
        body = {"EIf": [2, infix("ComparisonEquals", ARG0, {"EInt64": [3, index]}),
                        {"EInt64": [4, index * 10]}, body]}
    return body


ENTITIES["else-if-hash"] = fn("Hosted.elseIfChain", [("x", INT64)], INT64, else_if_chain(150))


# `type Overflow = | Overflow`: one case, named like its type, as in Stdlib.Math.
OVERFLOW_TYPE = dict(hash={"Hash": ["overflow-type-hash"]}, description="", deprecated={"NotDeprecated": []},
    declaration=dict(typeParams=[], definition={"Enum": [[dict(name="Overflow", fields=[], description="")]]}))
OVERFLOW_NAME = dict(originalName=["Hosted", "Overflow"], resolved={"Ok": [dict(
    name={"Package": [{"Hash": ["overflow-type-hash"]}]},
    location=dict(owner="Hosted", modules=[], name="Overflow"))]})
ENTITIES["overflow-fn-hash"] = fn("Hosted.overflowName", [("u", {"TUnit": []})], {"TString": []},
    {"EMatch": [1, {"EEnum": [2, OVERFLOW_NAME, [], "Overflow", []]}, [
        dict(pat={"MPEnum": [3, "Overflow", []]}, whenCondition=None,
             rhs={"EString": [4, [{"StringText": ["overflow"]}]]})]]})
TYPES["overflow-type-hash"] = ("Hosted.Overflow", OVERFLOW_TYPE)


def main():
    compiler = str(Path(sys.argv[1]).resolve())
    for hash_, (_, body) in [*ENTITIES.items(), *VALUES.items()]:
        body["hash"] = {"Hash": [hash_]}

    class Handler(http.server.BaseHTTPRequestHandler):
        def do_GET(self):
            parts = self.path.strip("/").split("/")
            payload = None
            if len(parts) == 3 and parts[:2] == ["function", "find"]:
                for hash_, (name, _) in ENTITIES.items():
                    if name == parts[2]:
                        payload = {"Hash": [hash_]}
                if parts[2] in FIND_ALSO:
                    payload = {"Hash": [FIND_ALSO[parts[2]]]}
            elif len(parts) == 3 and parts[:2] == ["value", "find"]:
                for hash_, (name, _) in VALUES.items():
                    if name == parts[2]:
                        payload = {"Hash": [hash_]}
                if parts[2] in FIND_ALSO_VALUES:
                    payload = {"Hash": [FIND_ALSO_VALUES[parts[2]]]}
            elif len(parts) == 4 and parts[:3] == ["value", "get", "with-location"]:
                if parts[3] in VALUES:
                    name, body = VALUES[parts[3]]
                    payload = dict(entity=body, location=location(name))
            elif len(parts) == 4 and parts[:3] == ["type", "get", "with-location"]:
                if parts[3] in TYPES:
                    name, body = TYPES[parts[3]]
                    payload = dict(entity=body, location=location(name))
            elif len(parts) == 4 and parts[:3] == ["function", "get", "with-location"]:
                if parts[3] in ENTITIES:
                    name, body = ENTITIES[parts[3]]
                    payload = dict(entity=body, location=location(name))
            self.send_response(200 if payload else 404)
            self.end_headers()
            self.wfile.write(json.dumps(payload).encode())

        def log_message(self, *_):
            pass

    with http.server.ThreadingHTTPServer(("127.0.0.1", 0), Handler) as server:
        threading.Thread(target=server.serve_forever, daemon=True).start()
        with tempfile.TemporaryDirectory(prefix="hosted-syntax-") as temporary:
            directory = Path(temporary)
            cache = darkc_cache.flags(compiler, temporary)
            env = dict(os.environ)
            source = directory / "input.dark"
            program = directory / "program"

            def compile_with(flags, text):
                source.write_text(text)
                return subprocess.run([compiler, *cache, "-q", "--emit-result", *flags, "--package-server",
                    f"http://127.0.0.1:{server.server_port}", str(source), "-o", str(program)],
                    env=env, capture_output=True, text=True, timeout=300)

            def compile_(text):
                return compile_with([], text)

            def run(text):
                result = compile_(text)
                assert result.returncode == 0, text + result.stdout + result.stderr
                printed = subprocess.check_output([str(program)], text=True, timeout=10).rstrip("\n")
                try:
                    return json.loads(printed)
                except json.JSONDecodeError:
                    return printed

            assert run("Hosted.operators 10L\n") == 1036
            assert run("Hosted.pipePlus 41L\n") == 42
            assert run("Hosted.deepAdds 1L\n") == 181
            assert [run(f"Hosted.elseIfChain {x}L\n") for x in (0, 149, 150)] == [0, 1490, -1]
            assert run("Hosted.builtinOps 50z\n") is True
            assert run("Hosted.overflowName ()\n") == "overflow"
            assert run("Hosted.describeNumber 42L\n") == 42
            assert run("Hosted.renamedBuiltins 1L\n") is True
            assert run("Hosted.moduleBuiltins 1L\n") == "AB"
            assert run("Hosted.usesHelper 41L\n") == 42
            assert run("Hosted.mapWithValue 1L\n") == [10, 20]
            assert run("Hosted.counts 7L\n") == 3
            assert run("Hosted.boxed 42L\n") == 42
            assert run("Hosted.slices 3L\n") == "cd"
            assert run("Hosted.conversions 100L\n") == 103
            assert run('Hosted.bytesLen (Stdlib.Blob.fromString "abc")\n') == 3
            assert run("Hosted.emptyBytesLen 1L\n") == 0
            assert run("Hosted.keywords 1L\n") == ["let", "val", "in", "if", "elif", "then", "else",
                "type", "trait", "impl", "of", "match", "with", "fun", "when", "true", "false", "_"]
            assert run("Hosted.firstOk 7L\n") == 7
            assert run("Hosted.callsShared 7L\n") == 7
            assert run("Hosted.readsShared 7L\n") == [1, 2]
            assert run("Hosted.B.secondIds\n") == [1, 2]
            assert run("Hosted.clipped 3L\n") == "abc"
            assert run("Hosted.closeBad 1L\n") == 9
            assert run("Hosted.sleepZero 1L\n") == 0
            assert run("Hosted.B.second 7L\n") == 7
            current = compile_with([], "Hosted.int16Zero(1)\n")
            assert current.returncode == 0, current.stdout + current.stderr
            assert subprocess.check_output([str(program)], text=True, timeout=10) == "-7s16\n"
            assert run("Hosted.dictLast 5L\n") == 1
            assert run("Hosted.recordKey 5L\n") == 1
            assert run("Hosted.tagged 7L\n") == 7
            assert run("Hosted.secondName 4L\n") == 4
            assert [run(f"Hosted.asPatterns {x}L\n") for x in (5, 7, 1)] == [51, 14, 0]
            assert run("Hosted.headPlusLength [5L, 6L]\n") == 7
            assert run("Hosted.headPlusLength []\n") == 0
            assert run("Hosted.applyPair (20L, fun x -> x + 22L)\n") == 42
            assert [run(f"Hosted.charKind {c}\n") for c in ("'\\\\'", "'\\n'", "'\\''", "'x'")] == \
                ["backslash", "newline", "quote", "other"]
            assert run("Hosted.tabChar 1L == '\\t'\n") is True
            assert run("Hosted.braces 1L\n") == "a{b}c"
            assert run("Hosted.int128Power 2Q\n") == "8s128"
            assert run("Hosted.builtinMore 7L\n") == 1
            assert run("Hosted.builtinOps 52z\n") is False
            assert run("Hosted.builtinPoly 2L\n") is True
            assert run("Hosted.builtinPoly 0L\n") is False
            assert run("Hosted.builtinBitwise 13L\n") == -14
            assert run("Hosted.doubleBig 12345678901234567890z\n") == "24691357802469135780z"
            assert run("Hosted.isHalf 0.5\n") is True
            assert run("Hosted.isHalf 0.25\n") is False
            assert str(run('Stdlib.Blob.length (Hosted.sameBytes (Stdlib.Blob.fromString "abc"))\n')) == "3"
            assert run("Hosted.recordPattern 5L\n") == 1
            assert run("Hosted.recordPattern 7L\n") == 7
            for text, feature in (("Hosted.unknownPattern 1L\n", "uses the match pattern MPFuture"),):
                refused = compile_(text)
                output = refused.stdout + refused.stderr
                assert refused.returncode != 0, output
                assert "can't compile: " + feature in output, output
            # A batch report gives each failure a one-line reason an audit can count.
            items = []
            for index, text in enumerate(("Hosted.pipePlus 1L\n", "Hosted.unknownPattern 1L\n",
                                          'Stdlib.Dict.noSuchFunction (Dict { a: 1L }) "a"\n')):
                item = directory / f"item{index}.dark"
                item.write_text(text)
                items.append(dict(kind="function", name=f"item{index}", source=str(item),
                                  output=str(directory / f"item{index}.out")))
            manifest, report = directory / "manifest.json", directory / "report.jsonl"
            manifest.write_text(json.dumps(items))
            subprocess.run([compiler, "--batch", *cache, "-q", "--package-server",
                f"http://127.0.0.1:{server.server_port}", "--manifest", str(manifest),
                "--keep-going", "--report", str(report)], env=env, capture_output=True, timeout=300)
            reasons = [json.loads(line)["reason"] for line in report.read_text().splitlines()]
            assert reasons == ["", "uses the match pattern MPFuture, which this compiler does not support",
                "uses function or value Stdlib.Dict.noSuchFunction, which the compiler does not define"], reasons
            # --check answers per package item, without a caller or arguments.
            checked = subprocess.run([compiler, *cache, "--check", "--package-server",
                f"http://127.0.0.1:{server.server_port}", "Hosted.pipePlus", "Hosted.price",
                "Hosted.unknownPattern", "Hosted.__helper"],
                env=env, capture_output=True, text=True, timeout=300)
            assert checked.returncode == 1, checked.stdout + checked.stderr
            assert checked.stdout.splitlines() == [
                "Hosted.pipePlus: compiles",
                "Hosted.price: compiles",
                "Hosted.unknownPattern: can't compile: uses the match pattern MPFuture, which this compiler does not support",
                "Hosted.__helper: compiles",
            ], checked.stdout + checked.stderr
            # A rendered package unit, which converts its own stdlib calls, is not
            # converted a second time as the script is.
            current = subprocess.run([compiler, *cache, "--package-server",
                f"http://127.0.0.1:{server.server_port}", "--check", "Hosted.bytesLen",
                "Hosted.conversions", "Hosted.recordKey"], env=env, capture_output=True, text=True, timeout=300)
            assert current.stdout.splitlines() == ["Hosted.bytesLen: compiles",
                "Hosted.conversions: compiles", "Hosted.recordKey: compiles"], current.stdout + current.stderr
        server.shutdown()
    print("Hosted operators, pipes, BigInt, Bytes and float patterns render; unsupported features name themselves, and batch and --check reports give the reason")


if __name__ == "__main__":
    main()
