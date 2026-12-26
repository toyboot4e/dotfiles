# Builds Violentmonkey's storage.local contents with the given userscripts installed.
# Mirrors `parseMeta` and `parseScript` upstream: scripts live under `scr:<id>` and `code:<id>`.
{ lib }:
sources:
let
  listKeys = [
    "include"
    "exclude"
    "match"
    "excludeMatch"
    "require"
    "grant"
  ];
  camelCase =
    key:
    let
      words = lib.splitString "-" key;
    in
    lib.head words + lib.concatMapStrings lib.toSentenceCase (lib.tail words);

  parseMeta =
    code:
    let
      header = lib.head (lib.splitString "// ==/UserScript==" code);
      items = lib.filter (item: item != null) (
        map (builtins.match "// @([^[:space:]]+)[[:space:]]*(.*)") (lib.splitString "\n" header)
      );
      entries = map (item: {
        name = camelCase (lib.head item);
        value = lib.trim (lib.last item);
      }) items;
      values = key: map (entry: entry.value) (lib.filter (entry: entry.name == key) entries);
    in
    assert lib.assertMsg (values "resource" == [ ]) "@resource is not supported";
    assert lib.assertMsg (values "require" == [ ]) "@require is not supported";
    lib.listToAttrs entries // lib.genAttrs listKeys values // { resources = { }; };

  mkScript =
    id: source:
    let
      code = builtins.readFile source;
    in
    {
      "scr:${toString id}" = {
        meta = parseMeta code;
        custom = { };
        config = {
          enabled = 1;
          # Nix pins the version; an update would be reverted by the next activation
          shouldUpdate = 0;
          removed = 0;
        };
        props = {
          inherit id;
          position = id;
        };
      };
      "code:${toString id}" = code;
    };
in
lib.mergeAttrsList (lib.imap1 mkScript sources)
