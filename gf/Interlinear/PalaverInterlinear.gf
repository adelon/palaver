-- Each interlinear linearization starts with a format marker: ilV1, ilV2 or
-- ilV3 (format versions, not the GF verb categories; ilV3 is also the cell tag
-- for three-place verbs). English uses format 2: one cell per word or
-- grammatical marker. Finnish uses format 3, which adds each word split into
-- morphemes. Finnish marks a sentence it can't gloss with the format-1
-- UNSUPPORTED envelope. English has no such marker; its linearization fails
-- instead (see the lindef in PalaverCourseEngInterlinear).
resource PalaverInterlinear = open Prelude in {
flags coding=utf8 ;

oper
  ilV1 : Str = "__PALAVER_IL_V1__" ;
  ilV2 : Str = "__PALAVER_IL_V2__" ;
  ilUnsupported : Str = "__PALAVER_IL_UNSUPPORTED__" ;
  ilCells : Str = "__PALAVER_IL_CELLS__" ;
  ilEnd : Str = "__PALAVER_IL_END__" ;
  ilLex : Str = "__PALAVER_IL_LEX__" ;
  ilGrammar : Str = "__PALAVER_IL_GRAMMAR__" ;
  ilPunct : Str = "__PALAVER_IL_PUNCT__" ;
  ilSurface : Str = "__PALAVER_IL_SURFACE__" ;
  ilFieldEnd : Str = "__PALAVER_IL_FIELD_END__" ;
  ilRoot : Str = "__PALAVER_IL_ROOT__" ;
  ilExpr : Str = "__PALAVER_IL_EXPR__" ;
  ilInherent : Str = "__PALAVER_IL_INHERENT__" ;
  ilForms : Str = "__PALAVER_IL_FORMS__" ;
  ilGroup : Str = "__PALAVER_IL_GROUP__" ;
  ilGroupEnd : Str = "__PALAVER_IL_GROUP_END__" ;
  ilCellEnd : Str = "__PALAVER_IL_CELL_END__" ;
  ilN : Str = "__PALAVER_IL_N__" ;
  ilV : Str = "__PALAVER_IL_V__" ;
  ilAdv : Str = "__PALAVER_IL_ADV__" ;
  ilConj : Str = "__PALAVER_IL_CONJ__" ;
  ilA : Str = "__PALAVER_IL_A__" ;
  ilV2Root : Str = "__PALAVER_IL_V2_ROOT__" ;
  ilV3 : Str = "__PALAVER_IL_V3__" ;
  ilV2V : Str = "__PALAVER_IL_V2V__" ;
  ilVS : Str = "__PALAVER_IL_VS__" ;
  ilPron : Str = "__PALAVER_IL_PRON__" ;
  ilPrep : Str = "__PALAVER_IL_PREP__" ;
  ilSubj : Str = "__PALAVER_IL_SUBJ__" ;
  ilDot : Str = "__PALAVER_IL_DOT__" ;
  ilComma : Str = "__PALAVER_IL_COMMA__" ;
  ilSemicolon : Str = "__PALAVER_IL_SEMICOLON__" ;
  ilColon : Str = "__PALAVER_IL_COLON__" ;
  ilBang : Str = "__PALAVER_IL_BANG__" ;
  ilQuestion : Str = "__PALAVER_IL_QUESTION__" ;

  unsupportedEnvelope : Str = ilV1 ++ ilUnsupported ++ ilEnd ;

  cellsEnvelopeV2 : Str -> Str = \cells ->
    ilV2 ++ ilCells ++ cells ++ ilEnd ;

  tagGroup : Str -> Str = \tags ->
    ilGroup ++ tags ++ ilGroupEnd ;

  lexicalCell : Str -> Str -> Str -> Str -> Str -> Str =
    \surface,root,expr,inherent,forms ->
      ilLex ++ ilSurface ++ surface ++ ilFieldEnd ++
      ilRoot ++ root ++ ilExpr ++ expr ++
      ilInherent ++ inherent ++ ilFieldEnd ++
      ilForms ++ forms ++ ilFieldEnd ++ ilCellEnd ;

  -- V3 adds a segmented object-language field to lexical cells.
  cellsEnvelopeV3 : Str -> Str = \cells -> ilV3 ++ ilCells ++ cells ++ ilEnd ;
  segmentedLexicalCell : Str -> Str -> Str -> Str -> Str -> Str -> Str =
    \surface,morphemes,root,expr,inherent,forms ->
      ilLex ++ ilSurface ++ surface ++ ilFieldEnd ++
      "__PALAVER_IL_MORPHEMES__" ++ morphemes ++ ilFieldEnd ++
      ilRoot ++ root ++ ilExpr ++ expr ++
      ilInherent ++ inherent ++ ilFieldEnd ++
      ilForms ++ forms ++ ilFieldEnd ++ ilCellEnd ;
  atomicLexicalCell : Str -> Str -> Str -> Str -> Str -> Str =
    \surface,root,expr,inherent,forms -> segmentedLexicalCell surface surface root expr inherent forms ;

  grammarCell : Str -> Str -> Str = \surface,forms ->
    ilGrammar ++ ilSurface ++ surface ++ ilFieldEnd ++
    ilForms ++ forms ++ ilFieldEnd ++ ilCellEnd ;

  dotCell : Str = ilPunct ++ ilDot ++ ilCellEnd ;
  commaCell : Str = ilPunct ++ ilComma ++ ilCellEnd ;
  semicolonCell : Str = ilPunct ++ ilSemicolon ++ ilCellEnd ;
  colonCell : Str = ilPunct ++ ilColon ++ ilCellEnd ;
  bangCell : Str = ilPunct ++ ilBang ++ ilCellEnd ;
  questionCell : Str = ilPunct ++ ilQuestion ++ ilCellEnd ;
}
