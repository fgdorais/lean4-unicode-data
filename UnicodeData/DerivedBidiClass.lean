/-
Copyright © 2026 François G. Dorais. All rights reserved.
Released under Apache 2.0 license as described in the file LICENSE.
-/
module
import Batteries.Data.Nat.Bisect
import UnicodeBasic.CharacterDatabase
public import UnicodeBasic.Types

namespace Unicode

/-- Structure containing data from `extracted/DerivedBidiClass.txt` -/
public structure DerivedBidiClass where
  /-- Ranges listed in the file, sorted by code point -/
  public ranges : Array (UInt32 × UInt32 × BidiClass) := #[]
  /-- Default values for code points not listed in the file, from its `@missing` lines

    Later entries take precedence over earlier ones. -/
  public missing : Array (UInt32 × UInt32 × BidiClass) := #[]
deriving Inhabited, Repr

/-- Raw string from `extracted/DerivedBidiClass.txt` -/
protected def DerivedBidiClass.txt := include_str "../data/ucd/extracted/DerivedBidiClass.txt"

/-- Bidi class from its long name, as used in `@missing` lines -/
private def ofLongName? : String → Option BidiClass
  | "Left_To_Right" => some .L
  | "Right_To_Left" => some .R
  | "Arabic_Letter" => some .AL
  | "European_Number" => some .EN
  | "European_Separator" => some .ES
  | "European_Terminator" => some .ET
  | "Arabic_Number" => some .AN
  | "Common_Separator" => some .CS
  | "Nonspacing_Mark" => some .NSM
  | "Boundary_Neutral" => some .BN
  | "Paragraph_Separator" => some .B
  | "Segment_Separator" => some .S
  | "White_Space" => some .WS
  | "Other_Neutral" => some .ON
  | "Left_To_Right_Embedding" => some .LRE
  | "Left_To_Right_Override" => some .LRO
  | "Right_To_Left_Embedding" => some .RLE
  | "Right_To_Left_Override" => some .RLO
  | "Pop_Directional_Format" => some .PDF
  | "Left_To_Right_Isolate" => some .LRI
  | "Right_To_Left_Isolate" => some .RLI
  | "First_Strong_Isolate" => some .FSI
  | "Pop_Directional_Isolate" => some .PDI
  | _ => none

/-- Parse a code point or a range of code points -/
private def parseRange (s : String.Slice) : UInt32 × UInt32 :=
  match s.split ".." |>.toList with
  | [c] => (ofHexString! c, ofHexString! c)
  | [c₀, c₁] => (ofHexString! c₀, ofHexString! c₁)
  | _ => panic! "invalid record in DerivedBidiClass.txt"

/-- Parsed data from `extracted/DerivedBidiClass.txt` -/
public def DerivedBidiClass.data : Thunk DerivedBidiClass := .mk fun _ => Id.run do
  let stream := UCDStream.ofString DerivedBidiClass.txt (withComments := true)
  let mut data : DerivedBidiClass := {}
  for (record, comment) in stream do
    if record.size == 2 then
      let (c₀, c₁) := parseRange record[0]!
      data := {data with ranges := data.ranges.push (c₀, c₁, BidiClass.ofAbbrev! record[1]!)}
    else if let some line := (comment.dropPrefix? "#").bind (·.trimAscii.dropPrefix? "@missing:") then
      match line.split ";" |>.toList.map (·.trimAscii) with
      | [r, v] =>
        let (c₀, c₁) := parseRange r
        match ofLongName? v.copy with
        | some bc => data := {data with missing := data.missing.push (c₀, c₁, bc)}
        | none => panic! "invalid @missing line in DerivedBidiClass.txt"
      | _ => panic! "invalid @missing line in DerivedBidiClass.txt"
  return {data with ranges := data.ranges.qsort (·.1 < ·.1)}

/-- Get the bidi class of a code point from `extracted/DerivedBidiClass.txt`

  Code points not listed in the file get the value of the last `@missing` line that covers
  them. This gives the correct default for unassigned code points, such as `R` in the Hebrew
  block and `ET` in the Currency Symbols block. -/
public def DerivedBidiClass.get (code : UInt32) : BidiClass := Id.run do
  let data := DerivedBidiClass.data.get
  let ranges := data.ranges
  let p i := decide (i < ranges.size) && ranges[i]!.1 ≤ code
  if h : 0 < ranges.size ∧ ranges[0]!.1 ≤ code then
    let i := Nat.bisect (p := p) h.1 (by simp only [p, h.1, h.2, decide_true, Bool.and_self]) (by simp [p])
    let (_, c₁, bc) := ranges[i]!
    if code ≤ c₁ then return bc
  let mut bc := BidiClass.L
  for (c₀, c₁, v) in data.missing do
    if c₀ ≤ code && code ≤ c₁ then
      bc := v
  return bc
