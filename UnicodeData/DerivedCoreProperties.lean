/-
Copyright © 2026 François G. Dorais. All rights reserved.
Released under Apache 2.0 license as described in the file LICENSE.
-/
module
import Batteries.Data.Nat.Bisect
import UnicodeBasic.Types
import UnicodeBasic.CharacterDatabase

namespace Unicode

/-- Structure containing supported character properties from `DerivedCoreProperties.txt` -/
public structure DerivedCoreProperties where
  /-- property `ID_Start` -/
  public idStart : Array (UInt32 × Option UInt32) := #[]
  /-- property `ID_Continue` -/
  public idContinue : Array (UInt32 × Option UInt32) := #[]
  /-- property `XID_Start` -/
  public xidStart : Array (UInt32 × Option UInt32) := #[]
  /-- property `XID_Continue` -/
  public xidContinue : Array (UInt32 × Option UInt32) := #[]
  /-- property `Grapheme_Base` -/
  public graphemeBase : Array (UInt32 × Option UInt32) := #[]
  /-- property `Grapheme_Extend` -/
  public graphemeExtend : Array (UInt32 × Option UInt32) := #[]
deriving Inhabited, Repr

/-- Raw string from `DerivedCoreProperties.txt` -/
protected def DerivedCoreProperties.txt := include_str "../data/ucd/DerivedCoreProperties.txt"

/-- Parsed data from `DerivedCoreProperties.txt` -/
public def DerivedCoreProperties.data : Thunk DerivedCoreProperties := .mk fun _ => Id.run do
  let stream := UCDStream.ofString DerivedCoreProperties.txt
  let mut list : DerivedCoreProperties := {}
  for record in stream do
    let val : UInt32 × Option UInt32 :=
      match record[0]!.split ".." |>.toList with
      | [c] => (ofHexString! c, none)
      | [c₀, c₁] => (ofHexString! c₀, some <| ofHexString! c₁)
      | _ => panic! "invalid record in DerivedCoreProperties.txt"
    if record[1]! == "ID_Start" then
      list := {list with idStart := list.idStart.push val}
    if record[1]! == "ID_Continue" then
      list := {list with idContinue := list.idContinue.push val}
    if record[1]! == "XID_Start" then
      list := {list with xidStart := list.xidStart.push val}
    if record[1]! == "XID_Continue" then
      list := {list with xidContinue := list.xidContinue.push val}
    if record[1]! == "Grapheme_Base" then
      list := {list with graphemeBase := list.graphemeBase.push val}
    if record[1]! == "Grapheme_Extend" then
      list := {list with graphemeExtend := list.graphemeExtend.push val}
  return list

/-- Binary search for the last entry with start at most `code` -/
private def find (code : UInt32) (data : Array (UInt32 × Option UInt32)) : Nat :=
  let p i := decide (i < data.size) && data[i]!.fst ≤ code
  if h : 0 < data.size ∧ data[0]!.fst ≤ code then
    Nat.bisect (p := p) h.1 (by simp only [p, h.1, h.2, decide_true, Bool.and_self]) (by simp [p])
  else
    panic! "invalid binary search start"

/-- Check if code point has `ID_Start` property from `DerivedCoreProperties.txt` -/
@[inline]
public def DerivedCoreProperties.isIDStart (code : UInt32) : Bool :=
  let data := DerivedCoreProperties.data.get.idStart
  if data.size == 0 || code < data[0]!.fst then false else
    match data[find code data]! with
    | (val, none) => code == val
    | (_, some top) => code <= top

/-- Check if code point has `ID_Continue` property from `DerivedCoreProperties.txt` -/
@[inline]
public def DerivedCoreProperties.isIDContinue (code : UInt32) : Bool :=
  let data := DerivedCoreProperties.data.get.idContinue
  if data.size == 0 || code < data[0]!.fst then false else
    match data[find code data]! with
    | (val, none) => code == val
    | (_, some top) => code <= top

/-- Check if code point has `XID_Start` property from `DerivedCoreProperties.txt` -/
@[inline]
public def DerivedCoreProperties.isXIDStart (code : UInt32) : Bool :=
  let data := DerivedCoreProperties.data.get.xidStart
  if data.size == 0 || code < data[0]!.fst then false else
    match data[find code data]! with
    | (val, none) => code == val
    | (_, some top) => code <= top

/-- Check if code point has `XID_Continue` property from `DerivedCoreProperties.txt` -/
@[inline]
public def DerivedCoreProperties.isXIDContinue (code : UInt32) : Bool :=
  let data := DerivedCoreProperties.data.get.xidContinue
  if data.size == 0 || code < data[0]!.fst then false else
    match data[find code data]! with
    | (val, none) => code == val
    | (_, some top) => code <= top

/-- Check if code point has `Grapheme_Base` property from `DerivedCoreProperties.txt` -/
@[inline]
public def DerivedCoreProperties.isGraphemeBase (code : UInt32) : Bool :=
  let data := DerivedCoreProperties.data.get.graphemeBase
  if data.size == 0 || code < data[0]!.fst then false else
    match data[find code data]! with
    | (val, none) => code == val
    | (_, some top) => code <= top

/-- Check if code point has `Grapheme_Extend` property from `DerivedCoreProperties.txt` -/
@[inline]
public def DerivedCoreProperties.isGraphemeExtend (code : UInt32) : Bool :=
  let data := DerivedCoreProperties.data.get.graphemeExtend
  if data.size == 0 || code < data[0]!.fst then false else
    match data[find code data]! with
    | (val, none) => code == val
    | (_, some top) => code <= top
