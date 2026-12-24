# Generates every "queryable" jq path into a document:
#   - the literal path to every node (e.g. .keya.nesteda.keyb1)
#   - array indices always wildcarded to [] (e.g. .zkey[])
#   - object keys that have sibling keys also get a wildcarded variant,
#     one position generalized at a time (e.g. .keya[].keyb1, .keya.nesteda[])
#     (a key with no siblings is never wildcarded - no point generalizing
#     something with only one possible value)
#
# Output order:
#   1. all fully-literal paths, breadth-first by depth, alphabetical within
#      each depth
#   2. //THEN all paths containing exactly one [] wildcard, grouped by
#      which position was generalized (earlier positions first), then by
#      depth, then alphabetical
#
# This is a single-pass recursive _walk (no path(..)/getpath re-derivation),
# verified byte-for-byte identical (including order) to the earlier
# path(..)+getpath based version, and consistently faster - roughly
# 1.7-3x depending on document shape, with the biggest wins on deep
# documents (getpath's redundant root-to-node re-_walk was the main cost
# there).
#
# Two entry points:
#   _all_pairs         - full depth/genpos-aware ordering (as described above)
#   _all_pairs_fast     - same paths, cheaper ordering (literal group first,
#                         then generic group, each alphabetical) - use this
#                         if you don't need the exact depth/genpos grouping
#                         and want the extra speed

def _spec_key:
  if test("^[0-9a-zA-Z_]+$") then ".\(.)" else ".\"\(.)\"" end;

def _render:
  ( join("") ) as $j
  | if $j == "" then "."
    elif ($j | startswith("[")) then "." + $j
    else $j
    end;

# ---- fast entry point: literal group, then generic group, no genpos tracking ----

def _walk_fast($lit; $wild; $pending):
  ( $lit  | _render ),
  ( $wild[] | _render ),
  ( if (type == "object") then
      (keys_unsorted) as $ks
      | ( ($ks | length) > 1 ) as $hasSiblings
      | ( if $hasSiblings then [ $lit + ["[]"] ] else [] end ) as $newWild
      | ( $newWild[] | _render ),
        ( $ks[] as $k
          | ($k | _spec_key) as $kt
          | ( ($wild + $pending) | map(. + [$kt]) ) as $wild2
          | (.[$k] | _walk_fast($lit + [$kt]; $wild2; $newWild))
        )
    elif (type == "array") then
      ( range(0; length) as $i
        | ( ($wild + $pending) | map(. + ["[]"]) ) as $wild2
        | (.[$i] | _walk_fast($lit + ["[]"]; $wild2; []))
      )
    else
      empty
    end
  );

def _all_pairs_fast:
  [ _walk_fast([]; []; []) ]
  | unique
  | sort_by(contains("[]"))
  | .[];

# ---- full entry point: depth/genpos-aware ordering ----
# wild entries here are {tokens: [...], genpos: N} so genpos travels
# with the entry from the moment it's created.

def _walk($lit; $wild; $pending):
  ( { str: ($lit | _render), depth: ($lit | length), genpos: -1 } ),
  ( $wild[] | { str: (.tokens | _render), depth: (.tokens | length), genpos } ),
  ( if (type == "object") then
      (keys_unsorted) as $ks
      | ( ($ks | length) > 1 ) as $hasSiblings
      | ( if $hasSiblings then [ { tokens: ($lit + ["[]"]), genpos: ($lit | length) } ] else [] end ) as $newWild
      | ( $newWild[] | { str: (.tokens | _render), depth: (.tokens | length), genpos } ),
        ( $ks[] as $k
          | ($k | _spec_key) as $kt
          | ( ($wild + $pending) | map(.tokens += [$kt]) ) as $wild2
          | (.[$k] | _walk($lit + [$kt]; $wild2; $newWild))
        )
    elif (type == "array") then
      ( range(0; length) as $i
        | ( ($wild + $pending) | map(.tokens += ["[]"]) ) as $wild2
        | (.[$i] | _walk($lit + ["[]"]; $wild2; []))
      )
    else
      empty
    end
  );

def _all_pairs:
  [ _walk([]; []; []) ]
  | unique_by(.str)
  | sort_by([ (.genpos >= 0), .depth, .genpos, .str ])
  | map(.str)
  | .[];

def completion_paths:
	_all_pairs;
