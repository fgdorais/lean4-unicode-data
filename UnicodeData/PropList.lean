/-
Copyright © 2023-2025 François G. Dorais. All rights reserved.
Released under Apache 2.0 license as described in the file LICENSE.
-/
module
import Batteries.Data.Nat.Bisect
import UnicodeBasic.Types
import UnicodeBasic.CharacterDatabase

namespace Unicode

/-- Structure containing supported character properties from `PropList.txt` -/
public structure PropList where
  /-- property `Noncharacter_Code_Point` -/
  public noncharacterCodePoint : Array (UInt32 × Option UInt32) := #[]
  /-- property `White_Space` -/
  public whiteSpace : Array (UInt32 × Option UInt32) := #[]
  /-- property `Other_Math` -/
  public otherMath : Array (UInt32 × Option UInt32) := #[]
  /-- property `Other_Alphabetic` -/
  public otherAlphabetic : Array (UInt32 × Option UInt32) := #[]
  /-- property `Other_Lowercase` -/
  public otherLowercase : Array (UInt32 × Option UInt32) := #[]
  /-- property `Other_Uppercase` -/
  public otherUppercase : Array (UInt32 × Option UInt32) := #[]
  /-- property `Other_Default_Ignorable_Code_Point` -/
  public otherDefaultIgnorableCodePoint : Array (UInt32 × Option UInt32) := #[]
  /-- property `Prepended_Concatenation_Mark` -/
  public prependedConcatenationMark : Array (UInt32 × Option UInt32) := #[]
  /-- property `Variation_Selector` -/
  public variationSelector : Array (UInt32 × Option UInt32) := #[]
  /-- property `Deprecated` -/
  deprecated : Array (UInt32 × Option UInt32) := #[]
  /-- property `Other_ID_Start` -/
  public otherIDStart : Array (UInt32 × Option UInt32) := #[]
  /-- property `Other_ID_Continue` -/
  public otherIDContinue : Array (UInt32 × Option UInt32) := #[]
  /-- property `Pattern_Syntax` -/
  public patternSyntax : Array (UInt32 × Option UInt32) := #[]
  /-- property `Pattern_White_Space` -/
  public patternWhiteSpace : Array (UInt32 × Option UInt32) := #[]
  /-- property `ID_Compat_Math_Start` -/
  public idCompatMathStart : Array (UInt32 × Option UInt32) := #[]
  /-- property `ID_Compat_Math_Continue` -/
  public idCompatMathContinue : Array (UInt32 × Option UInt32) := #[]
  /-- property `ASCII_Hex_Digit` -/
  public asciiHexDigit : Array (UInt32 × Option UInt32) := #[]
  /-- property `Bidi_Control` -/
  public bidiControl : Array (UInt32 × Option UInt32) := #[]
  /-- property `Dash` -/
  public dash : Array (UInt32 × Option UInt32) := #[]
  /-- property `Diacritic` -/
  public diacritic : Array (UInt32 × Option UInt32) := #[]
  /-- property `Extender` -/
  public extender : Array (UInt32 × Option UInt32) := #[]
  /-- property `Hex_Digit` -/
  public hexDigit : Array (UInt32 × Option UInt32) := #[]
  /-- property `Hyphen` -/
  public hyphen : Array (UInt32 × Option UInt32) := #[]
  /-- property `IDS_Binary_Operator` -/
  public idsBinaryOperator : Array (UInt32 × Option UInt32) := #[]
  /-- property `IDS_Trinary_Operator` -/
  public idsTrinaryOperator : Array (UInt32 × Option UInt32) := #[]
  /-- property `IDS_Unary_Operator` -/
  public idsUnaryOperator : Array (UInt32 × Option UInt32) := #[]
  /-- property `Ideographic` -/
  public ideographic : Array (UInt32 × Option UInt32) := #[]
  /-- property `Join_Control` -/
  public joinControl : Array (UInt32 × Option UInt32) := #[]
  /-- property `Logical_Order_Exception` -/
  public logicalOrderException : Array (UInt32 × Option UInt32) := #[]
  /-- property `Modifier_Combining_Mark` -/
  public modifierCombiningMark : Array (UInt32 × Option UInt32) := #[]
  /-- property `Other_Grapheme_Extend` -/
  public otherGraphemeExtend : Array (UInt32 × Option UInt32) := #[]
  /-- property `Quotation_Mark` -/
  public quotationMark : Array (UInt32 × Option UInt32) := #[]
  /-- property `Radical` -/
  public radical : Array (UInt32 × Option UInt32) := #[]
  /-- property `Regional_Indicator` -/
  public regionalIndicator : Array (UInt32 × Option UInt32) := #[]
  /-- property `Sentence_Terminal` -/
  public sentenceTerminal : Array (UInt32 × Option UInt32) := #[]
  /-- property `Soft_Dotted` -/
  public softDotted : Array (UInt32 × Option UInt32) := #[]
  /-- property `Terminal_Punctuation` -/
  public terminalPunctuation : Array (UInt32 × Option UInt32) := #[]
  /-- property `Unified_Ideograph` -/
  public unifiedIdeograph : Array (UInt32 × Option UInt32) := #[]
deriving Inhabited, Repr

/-- Raw string from `PropList.txt` -/
protected def PropList.txt := include_str "../data/ucd/PropList.txt"

/-- Parsed data from `PropList.txt` -/
public def PropList.data : Thunk PropList := .mk fun _ => Id.run do
  let stream := UCDStream.ofString PropList.txt
  let mut list : PropList := {}
  for record in stream do
    let val : UInt32 × Option UInt32 :=
      match record[0]!.split ".." |>.toList with
      | [c] => (ofHexString! c, none)
      | [c₀, c₁] => (ofHexString! c₀, some <| ofHexString! c₁)
      | _ => panic! "invalid record in PropList.txt"
    if record[1]! == "Noncharacter_Code_Point" then
      list := {list with noncharacterCodePoint := list.noncharacterCodePoint.push val}
    if record[1]! == "White_Space" then
      list := {list with whiteSpace := list.whiteSpace.push val}
    if record[1]! == "Other_Math" then
      list := {list with otherMath := list.otherMath.push val}
    if record[1]! == "Other_Alphabetic" then
      list := {list with otherAlphabetic := list.otherAlphabetic.push val}
    if record[1]! == "Other_Lowercase" then
      list := {list with otherLowercase := list.otherLowercase.push val}
    if record[1]! == "Other_Uppercase" then
      list := {list with otherUppercase := list.otherUppercase.push val}
    if record[1]! == "Other_Default_Ignorable_Code_Point" then
      list := {list with otherDefaultIgnorableCodePoint := list.otherDefaultIgnorableCodePoint.push val}
    if record[1]! == "Prepended_Concatenation_Mark" then
      list := {list with prependedConcatenationMark := list.prependedConcatenationMark.push val}
    if record[1]! == "Variation_Selector" then
      list := {list with variationSelector := list.variationSelector.push val}
    if record[1]! == "Deprecated" then
      list := {list with deprecated := list.deprecated.push val}
    if record[1]! == "Other_ID_Start" then
      list := {list with otherIDStart := list.otherIDStart.push val}
    if record[1]! == "Other_ID_Continue" then
      list := {list with otherIDContinue := list.otherIDContinue.push val}
    if record[1]! == "Pattern_Syntax" then
      list := {list with patternSyntax := list.patternSyntax.push val}
    if record[1]! == "Pattern_White_Space" then
      list := {list with patternWhiteSpace := list.patternWhiteSpace.push val}
    if record[1]! == "ID_Compat_Math_Start" then
      list := {list with idCompatMathStart := list.idCompatMathStart.push val}
    if record[1]! == "ID_Compat_Math_Continue" then
      list := {list with idCompatMathContinue := list.idCompatMathContinue.push val}
    if record[1]! == "ASCII_Hex_Digit" then
      list := {list with asciiHexDigit := list.asciiHexDigit.push val}
    if record[1]! == "Bidi_Control" then
      list := {list with bidiControl := list.bidiControl.push val}
    if record[1]! == "Dash" then
      list := {list with dash := list.dash.push val}
    if record[1]! == "Diacritic" then
      list := {list with diacritic := list.diacritic.push val}
    if record[1]! == "Extender" then
      list := {list with extender := list.extender.push val}
    if record[1]! == "Hex_Digit" then
      list := {list with hexDigit := list.hexDigit.push val}
    if record[1]! == "Hyphen" then
      list := {list with hyphen := list.hyphen.push val}
    if record[1]! == "IDS_Binary_Operator" then
      list := {list with idsBinaryOperator := list.idsBinaryOperator.push val}
    if record[1]! == "IDS_Trinary_Operator" then
      list := {list with idsTrinaryOperator := list.idsTrinaryOperator.push val}
    if record[1]! == "IDS_Unary_Operator" then
      list := {list with idsUnaryOperator := list.idsUnaryOperator.push val}
    if record[1]! == "Ideographic" then
      list := {list with ideographic := list.ideographic.push val}
    if record[1]! == "Join_Control" then
      list := {list with joinControl := list.joinControl.push val}
    if record[1]! == "Logical_Order_Exception" then
      list := {list with logicalOrderException := list.logicalOrderException.push val}
    if record[1]! == "Modifier_Combining_Mark" then
      list := {list with modifierCombiningMark := list.modifierCombiningMark.push val}
    if record[1]! == "Other_Grapheme_Extend" then
      list := {list with otherGraphemeExtend := list.otherGraphemeExtend.push val}
    if record[1]! == "Quotation_Mark" then
      list := {list with quotationMark := list.quotationMark.push val}
    if record[1]! == "Radical" then
      list := {list with radical := list.radical.push val}
    if record[1]! == "Regional_Indicator" then
      list := {list with regionalIndicator := list.regionalIndicator.push val}
    if record[1]! == "Sentence_Terminal" then
      list := {list with sentenceTerminal := list.sentenceTerminal.push val}
    if record[1]! == "Soft_Dotted" then
      list := {list with softDotted := list.softDotted.push val}
    if record[1]! == "Terminal_Punctuation" then
      list := {list with terminalPunctuation := list.terminalPunctuation.push val}
    if record[1]! == "Unified_Ideograph" then
      list := {list with unifiedIdeograph := list.unifiedIdeograph.push val}
  return list

/-- Binary search for the last entry with start at most `code` -/
private def find (code : UInt32) (data : Array (UInt32 × Option UInt32)) : Nat :=
  let p i := decide (i < data.size) && data[i]!.fst ≤ code
  if h : 0 < data.size ∧ data[0]!.fst ≤ code then
    Nat.bisect (p := p) h.1 (by simp only [p, h.1, h.2, decide_true, Bool.and_self]) (by simp [p])
  else
    panic! "invalid binary search start"

/-- Check if code point has `Noncharacter_Code_Point` property from `PropList.txt` -/
@[inline]
public def PropList.isNoncharacterCodePoint (code : UInt32) : Bool :=
  let data := PropList.data.get.noncharacterCodePoint
  if data.size == 0 || code < data[0]!.fst then false else
    match data[find code data]! with
    | (val, none) => code == val
    | (_, some top) => code <= top

/-- Check if code point has `White_Space` property from `PropList.txt` -/
@[inline]
public def PropList.isWhiteSpace (code : UInt32) : Bool :=
  let data := PropList.data.get.whiteSpace
  if data.size == 0 || code < data[0]!.fst then false else
    match data[find code data]! with
    | (val, none) => code == val
    | (_, some top) => code <= top

/-- Check if code point has `Other_Math` property from `PropList.txt` -/
@[inline]
public def PropList.isOtherMath (code : UInt32) : Bool :=
  let data := PropList.data.get.otherMath
  if data.size == 0 || code < data[0]!.fst then false else
    match data[find code data]! with
    | (val, none) => code == val
    | (_, some top) => code <= top

/-- Check if code point has `Other_Alphabetic` property from `PropList.txt` -/
@[inline]
public def PropList.isOtherAlphabetic (code : UInt32) : Bool :=
  let data := PropList.data.get.otherAlphabetic
  if data.size == 0 || code < data[0]!.fst then false else
    match data[find code data]! with
    | (val, none) => code == val
    | (_, some top) => code <= top

/-- Check if code point has `Other_Lowercase` property from `PropList.txt` -/
@[inline]
public def PropList.isOtherLowercase (code : UInt32) : Bool :=
  let data := PropList.data.get.otherLowercase
  if data.size == 0 || code < data[0]!.fst then false else
    match data[find code data]! with
    | (val, none) => code == val
    | (_, some top) => code <= top

/-- Check if code point has `Other_Uppercase` property from `PropList.txt` -/
@[inline]
public def PropList.isOtherUppercase (code : UInt32) : Bool :=
  let data := PropList.data.get.otherUppercase
  if data.size == 0 || code < data[0]!.fst then false else
    match data[find code data]! with
    | (val, none) => code == val
    | (_, some top) => code <= top

/-- Check if code point has `Other_Default_Ignorable_Code_Point` property from `PropList.txt` -/
@[inline]
public def PropList.isOtherDefaultIgnorableCodePoint (code : UInt32) : Bool :=
  let data := PropList.data.get.otherDefaultIgnorableCodePoint
  if data.size == 0 || code < data[0]!.fst then false else
    match data[find code data]! with
    | (val, none) => code == val
    | (_, some top) => code <= top

/-- Check if code point has `Prepended_Concatenation_Mark` property from `PropList.txt` -/
@[inline]
public def PropList.isPrependedConcatenationMark (code : UInt32) : Bool :=
  let data := PropList.data.get.prependedConcatenationMark
  if data.size == 0 || code < data[0]!.fst then false else
    match data[find code data]! with
    | (val, none) => code == val
    | (_, some top) => code <= top

/-- Check if code point has `Variation_Selector` property from `PropList.txt` -/
@[inline]
public def PropList.isVariationSelector (code : UInt32) : Bool :=
  let data := PropList.data.get.variationSelector
  if data.size == 0 || code < data[0]!.fst then false else
    match data[find code data]! with
    | (val, none) => code == val
    | (_, some top) => code <= top

/-- Check if code point has `Deprecated` property from `PropList.txt` -/
@[inline]
public def PropList.isDeprecated (code : UInt32) : Bool :=
  let data := PropList.data.get.deprecated
  if data.size == 0 || code < data[0]!.fst then false else
    match data[find code data]! with
    | (val, none) => code == val
    | (_, some top) => code <= top

/-- Check if code point has `Other_ID_Start` property from `PropList.txt` -/
@[inline]
public def PropList.isOtherIDStart (code : UInt32) : Bool :=
  let data := PropList.data.get.otherIDStart
  if data.size == 0 || code < data[0]!.fst then false else
    match data[find code data]! with
    | (val, none) => code == val
    | (_, some top) => code <= top

/-- Check if code point has `Other_ID_Continue` property from `PropList.txt` -/
@[inline]
public def PropList.isOtherIDContinue (code : UInt32) : Bool :=
  let data := PropList.data.get.otherIDContinue
  if data.size == 0 || code < data[0]!.fst then false else
    match data[find code data]! with
    | (val, none) => code == val
    | (_, some top) => code <= top

/-- Check if code point has `Pattern_Syntax` property from `PropList.txt` -/
@[inline]
public def PropList.isPatternSyntax (code : UInt32) : Bool :=
  let data := PropList.data.get.patternSyntax
  if data.size == 0 || code < data[0]!.fst then false else
    match data[find code data]! with
    | (val, none) => code == val
    | (_, some top) => code <= top

/-- Check if code point has `Pattern_White_Space` property from `PropList.txt` -/
@[inline]
public def PropList.isPatternWhiteSpace (code : UInt32) : Bool :=
  let data := PropList.data.get.patternWhiteSpace
  if data.size == 0 || code < data[0]!.fst then false else
    match data[find code data]! with
    | (val, none) => code == val
    | (_, some top) => code <= top

/-- Check if code point has `ID_Compat_Math_Start` property from `PropList.txt` -/
@[inline]
public def PropList.isIDCompatMathStart (code : UInt32) : Bool :=
  let data := PropList.data.get.idCompatMathStart
  if data.size == 0 || code < data[0]!.fst then false else
    match data[find code data]! with
    | (val, none) => code == val
    | (_, some top) => code <= top

/-- Check if code point has `ID_Compat_Math_Continue` property from `PropList.txt` -/
@[inline]
public def PropList.isIDCompatMathContinue (code : UInt32) : Bool :=
  let data := PropList.data.get.idCompatMathContinue
  if data.size == 0 || code < data[0]!.fst then false else
    match data[find code data]! with
    | (val, none) => code == val
    | (_, some top) => code <= top

/-- Check if code point has `ASCII_Hex_Digit` property from `PropList.txt` -/
@[inline]
public def PropList.isASCIIHexDigit (code : UInt32) : Bool :=
  let data := PropList.data.get.asciiHexDigit
  if data.size == 0 || code < data[0]!.fst then false else
    match data[find code data]! with
    | (val, none) => code == val
    | (_, some top) => code <= top

/-- Check if code point has `Bidi_Control` property from `PropList.txt` -/
@[inline]
public def PropList.isBidiControl (code : UInt32) : Bool :=
  let data := PropList.data.get.bidiControl
  if data.size == 0 || code < data[0]!.fst then false else
    match data[find code data]! with
    | (val, none) => code == val
    | (_, some top) => code <= top

/-- Check if code point has `Dash` property from `PropList.txt` -/
@[inline]
public def PropList.isDash (code : UInt32) : Bool :=
  let data := PropList.data.get.dash
  if data.size == 0 || code < data[0]!.fst then false else
    match data[find code data]! with
    | (val, none) => code == val
    | (_, some top) => code <= top

/-- Check if code point has `Diacritic` property from `PropList.txt` -/
@[inline]
public def PropList.isDiacritic (code : UInt32) : Bool :=
  let data := PropList.data.get.diacritic
  if data.size == 0 || code < data[0]!.fst then false else
    match data[find code data]! with
    | (val, none) => code == val
    | (_, some top) => code <= top

/-- Check if code point has `Extender` property from `PropList.txt` -/
@[inline]
public def PropList.isExtender (code : UInt32) : Bool :=
  let data := PropList.data.get.extender
  if data.size == 0 || code < data[0]!.fst then false else
    match data[find code data]! with
    | (val, none) => code == val
    | (_, some top) => code <= top

/-- Check if code point has `Hex_Digit` property from `PropList.txt` -/
@[inline]
public def PropList.isHexDigit (code : UInt32) : Bool :=
  let data := PropList.data.get.hexDigit
  if data.size == 0 || code < data[0]!.fst then false else
    match data[find code data]! with
    | (val, none) => code == val
    | (_, some top) => code <= top

/-- Check if code point has `Hyphen` property from `PropList.txt` -/
@[inline]
public def PropList.isHyphen (code : UInt32) : Bool :=
  let data := PropList.data.get.hyphen
  if data.size == 0 || code < data[0]!.fst then false else
    match data[find code data]! with
    | (val, none) => code == val
    | (_, some top) => code <= top

/-- Check if code point has `IDS_Binary_Operator` property from `PropList.txt` -/
@[inline]
public def PropList.isIDSBinaryOperator (code : UInt32) : Bool :=
  let data := PropList.data.get.idsBinaryOperator
  if data.size == 0 || code < data[0]!.fst then false else
    match data[find code data]! with
    | (val, none) => code == val
    | (_, some top) => code <= top

/-- Check if code point has `IDS_Trinary_Operator` property from `PropList.txt` -/
@[inline]
public def PropList.isIDSTrinaryOperator (code : UInt32) : Bool :=
  let data := PropList.data.get.idsTrinaryOperator
  if data.size == 0 || code < data[0]!.fst then false else
    match data[find code data]! with
    | (val, none) => code == val
    | (_, some top) => code <= top

/-- Check if code point has `IDS_Unary_Operator` property from `PropList.txt` -/
@[inline]
public def PropList.isIDSUnaryOperator (code : UInt32) : Bool :=
  let data := PropList.data.get.idsUnaryOperator
  if data.size == 0 || code < data[0]!.fst then false else
    match data[find code data]! with
    | (val, none) => code == val
    | (_, some top) => code <= top

/-- Check if code point has `Ideographic` property from `PropList.txt` -/
@[inline]
public def PropList.isIdeographic (code : UInt32) : Bool :=
  let data := PropList.data.get.ideographic
  if data.size == 0 || code < data[0]!.fst then false else
    match data[find code data]! with
    | (val, none) => code == val
    | (_, some top) => code <= top

/-- Check if code point has `Join_Control` property from `PropList.txt` -/
@[inline]
public def PropList.isJoinControl (code : UInt32) : Bool :=
  let data := PropList.data.get.joinControl
  if data.size == 0 || code < data[0]!.fst then false else
    match data[find code data]! with
    | (val, none) => code == val
    | (_, some top) => code <= top

/-- Check if code point has `Logical_Order_Exception` property from `PropList.txt` -/
@[inline]
public def PropList.isLogicalOrderException (code : UInt32) : Bool :=
  let data := PropList.data.get.logicalOrderException
  if data.size == 0 || code < data[0]!.fst then false else
    match data[find code data]! with
    | (val, none) => code == val
    | (_, some top) => code <= top

/-- Check if code point has `Modifier_Combining_Mark` property from `PropList.txt` -/
@[inline]
public def PropList.isModifierCombiningMark (code : UInt32) : Bool :=
  let data := PropList.data.get.modifierCombiningMark
  if data.size == 0 || code < data[0]!.fst then false else
    match data[find code data]! with
    | (val, none) => code == val
    | (_, some top) => code <= top

/-- Check if code point has `Other_Grapheme_Extend` property from `PropList.txt` -/
@[inline]
public def PropList.isOtherGraphemeExtend (code : UInt32) : Bool :=
  let data := PropList.data.get.otherGraphemeExtend
  if data.size == 0 || code < data[0]!.fst then false else
    match data[find code data]! with
    | (val, none) => code == val
    | (_, some top) => code <= top

/-- Check if code point has `Quotation_Mark` property from `PropList.txt` -/
@[inline]
public def PropList.isQuotationMark (code : UInt32) : Bool :=
  let data := PropList.data.get.quotationMark
  if data.size == 0 || code < data[0]!.fst then false else
    match data[find code data]! with
    | (val, none) => code == val
    | (_, some top) => code <= top

/-- Check if code point has `Radical` property from `PropList.txt` -/
@[inline]
public def PropList.isRadical (code : UInt32) : Bool :=
  let data := PropList.data.get.radical
  if data.size == 0 || code < data[0]!.fst then false else
    match data[find code data]! with
    | (val, none) => code == val
    | (_, some top) => code <= top

/-- Check if code point has `Regional_Indicator` property from `PropList.txt` -/
@[inline]
public def PropList.isRegionalIndicator (code : UInt32) : Bool :=
  let data := PropList.data.get.regionalIndicator
  if data.size == 0 || code < data[0]!.fst then false else
    match data[find code data]! with
    | (val, none) => code == val
    | (_, some top) => code <= top

/-- Check if code point has `Sentence_Terminal` property from `PropList.txt` -/
@[inline]
public def PropList.isSentenceTerminal (code : UInt32) : Bool :=
  let data := PropList.data.get.sentenceTerminal
  if data.size == 0 || code < data[0]!.fst then false else
    match data[find code data]! with
    | (val, none) => code == val
    | (_, some top) => code <= top

/-- Check if code point has `Soft_Dotted` property from `PropList.txt` -/
@[inline]
public def PropList.isSoftDotted (code : UInt32) : Bool :=
  let data := PropList.data.get.softDotted
  if data.size == 0 || code < data[0]!.fst then false else
    match data[find code data]! with
    | (val, none) => code == val
    | (_, some top) => code <= top

/-- Check if code point has `Terminal_Punctuation` property from `PropList.txt` -/
@[inline]
public def PropList.isTerminalPunctuation (code : UInt32) : Bool :=
  let data := PropList.data.get.terminalPunctuation
  if data.size == 0 || code < data[0]!.fst then false else
    match data[find code data]! with
    | (val, none) => code == val
    | (_, some top) => code <= top

/-- Check if code point has `Unified_Ideograph` property from `PropList.txt` -/
@[inline]
public def PropList.isUnifiedIdeograph (code : UInt32) : Bool :=
  let data := PropList.data.get.unifiedIdeograph
  if data.size == 0 || code < data[0]!.fst then false else
    match data[find code data]! with
    | (val, none) => code == val
    | (_, some top) => code <= top
