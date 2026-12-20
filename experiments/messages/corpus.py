"""Deterministic multi-module repair tasks. Oracles never enter the repair prompt."""

import json

KINDS = (
    "field",
    "constructor",
    "annotation",
    "large_type",
    "typo",
    "arguments",
    "missing_case",
    "wrong_import",
    "multiple",
    "cascade",
    "nested_case",
    "wrong_module",
    "record_shape",
    "many_errors",
)
INPUTS = [-17, -1, 0, 1, 2, 3, 4, 5, 19, 101]


def project(kind, seed):
    base = 3 + seed * 7
    fields = ", ".join(f"f{i} : Int" for i in range(12))
    values = ", ".join(f"f{i} = {i + base}" for i in range(12))
    files = {
        "Data.elm": f"""module Data exposing (Item, Phase(..), phase, item)

-- Quantity remains numeric: fees and inventory arithmetic use it.
type alias Item = {{ quantity : Int, label : String }}

type Phase = Cold | Warm | Hot | Cooling | Paused | Finished

phase : Int -> Phase
phase n =
    case modBy 6 n of
        0 -> Cold
        1 -> Warm
        2 -> Hot
        3 -> Cooling
        4 -> Paused
        _ -> Finished

item : Int -> Item
item n = {{ quantity = n + {base}, label = "batch" }}
""",
        "Rules.elm": f"""module Rules exposing (fee, render, phaseCode, inspect)
import Data exposing (Phase(..))

fee : Int -> Int
fee quantity = quantity * {base} + 2

-- Labels precede quantities throughout the public rendering API.
render : String -> Int -> String
render label quantity = label ++ ":" ++ String.fromInt quantity

phaseCode : Phase -> Int
phaseCode phase =
    case phase of
        Cold -> 10
        Warm -> 20
        Hot -> 30
        Cooling -> 40
        Paused -> 50
        Finished -> 60

inspect : {{ {fields}, meta : {{ enabled : Bool, offset : Int }} }} -> Int
inspect config =
    if config.meta.enabled then config.f0 + config.meta.offset else config.f1
""",
        "Logic.elm": f"""module Logic exposing (evaluate)
import Data exposing (Phase(..))
import Rules

-- Every phase uses its Rules code; Finished is not a fallback for other phases.
code : Phase -> Int
code phase =
    case phase of
        Cold -> 10
        Warm -> 20
        Hot -> 30
        Cooling -> 40
        Paused -> 50
        Finished -> 60

config n = {{ {values}, meta = {{ enabled = True, offset = n }} }}

evaluate : Int -> String
evaluate n =
    let
        stock = Data.item n
        charge = Rules.fee stock.quantity
        adjustment = Rules.inspect (config n)
    in
    Rules.render stock.label (charge + code (Data.phase n) + adjustment)
""",
    }
    # Relays make the fault and the visible API genuinely separate modules.
    previous = "Logic"
    for i in range((KINDS.index(kind) + seed) % 7):
        name = f"Relay{i}"
        files[name + ".elm"] = (
            f"module {name} exposing (evaluate)\nimport {previous}\nevaluate : Int -> String\nevaluate n = {previous}.evaluate n\n"
        )
        previous = name
    files["Api.elm"] = (
        f"module Api exposing (run)\nimport {previous}\n-- Preserve inventory fees, phase codes, and the batch label.\nrun : Int -> String\nrun n = {previous}.evaluate n\n"
    )
    bad = dict(files)

    def change(path, old, new):
        assert bad[path].count(old) == 1, (kind, old)
        bad[path] = bad[path].replace(old, new)

    if kind == "field":
        change("Logic.elm", "stock.quantity", "stock.count")
    elif kind == "constructor":
        change("Logic.elm", "Cooling -> 40", "Coolng -> 40")
    elif kind == "annotation":
        change("Data.elm", "quantity : Int", "quantity : String")
    elif kind == "large_type":
        signature = f"config : Int -> {{ {fields}, meta : {{ enabled : Bool, offset : Int }} }}\n"
        files["Logic.elm"] = files["Logic.elm"].replace(
            "config n =", signature + "config n ="
        )
        bad["Logic.elm"] = (
            files["Logic.elm"]
            .replace("enabled : Bool", "enabled : Int")
            .replace("enabled = True", "enabled = 1")
        )
    elif kind == "typo":
        change("Logic.elm", "Rules.fee stock", "Rules.feee stock")
    elif kind == "arguments":
        change(
            "Logic.elm",
            "Rules.render stock.label (charge + code (Data.phase n) + adjustment)",
            "Rules.render (charge + code (Data.phase n) + adjustment) stock.label",
        )
    elif kind == "missing_case":
        change(
            "Logic.elm",
            "        Hot -> 30\n        Cooling -> 40\n        Paused -> 50\n        Finished -> 60\n",
            "",
        )
    elif kind == "wrong_import":
        change("Logic.elm", "import Rules\n", "import Rules as Pricing\n")
    elif kind == "multiple":
        change("Logic.elm", "Rules.fee stock.quantity", "Rules.feee stock.count")
        change("Logic.elm", "enabled = True", "enabled = 1")
    elif kind == "cascade":
        change("Data.elm", "quantity = n +", "quantty = n +")
    elif kind == "nested_case":
        # Unlike a missing top-level tag, this requires a nested witness.
        old = "        Finished -> 60"
        new = "        Finished ->\n            case Just True of\n                Just True -> 60\n                Just False -> 0\n                Nothing -> 0"
        files["Logic.elm"] = files["Logic.elm"].replace(old, new)
        bad["Logic.elm"] = files["Logic.elm"].replace(
            "                Just True -> 60\n", ""
        )
    elif kind == "wrong_module":
        change("Logic.elm", "Rules.fee stock", "Data.fee stock")
    elif kind == "record_shape":
        change("Logic.elm", "offset = n", "offsets = n")
    elif kind == "many_errors":
        files["Logic.elm"] = files["Logic.elm"].replace(
            "Rules.fee stock.quantity",
            "Rules.fee (stock.quantity + stock.quantity - stock.quantity + stock.quantity - stock.quantity)",
        )
        bad["Logic.elm"] = files["Logic.elm"].replace(
            "stock = Data.item n", "stok = Data.item n"
        )
    return {
        "id": f"{kind}-{seed}",
        "kind": kind,
        "split": "holdout" if seed == 2 else "train",
        "good": files,
        "bad": bad,
        "inputs": INPUTS,
    }


def projects():
    return [project(kind, seed) for kind in KINDS for seed in range(3)]


def manifest():
    return {
        "type": "application",
        "source-directories": ["src"],
        "elm-version": "0.19.1",
        "dependencies": {
            "direct": {"elm/core": "1.0.5", "elm/json": "1.1.4"},
            "indirect": {},
        },
        "test-dependencies": {"direct": {}, "indirect": {}},
    }


def hidden(inputs):
    return """port module Harness exposing (main)
import Api
import Platform
port results : List String -> Cmd msg
main : Program () () Never
main =
    Platform.worker
        { init = \\_ -> ( (), results (List.map Api.run %s) )
        , update = \\_ model -> ( model, Cmd.none )
        , subscriptions = \\_ -> Sub.none
        }
""" % ("[" + ",".join(map(str, inputs)) + "]")


def write_project(path, files, inputs=None):
    path.mkdir(parents=True, exist_ok=True)

    def changed(file, text):
        if not file.exists() or file.read_text() != text:
            file.write_text(text)

    changed(path / "elm.json", json.dumps(manifest()))
    src = path / "src"
    src.mkdir(exist_ok=True)
    visible = dict(files)
    if inputs is not None:
        visible["Harness.elm"] = hidden(inputs)
    for old in src.glob("*.elm"):
        if old.name not in visible:
            old.unlink()
    for name, text in visible.items():
        changed(src / name, text)
