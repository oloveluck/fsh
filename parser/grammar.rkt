#lang brag

;; The PUBLISHED grammar of FSH: a port of FSH.g4 (FHIR/sushi, vendored beside this file) to brag.
;; It is not what parses FSH: descent.rkt is, written by hand, and nothing a program runs loads this
;; module. It is here to say what FSH text is in the notation the official grammar uses, and it is
;; held to the parser by test (tests/descent-test.rkt): the parser brag builds from it gives, for
;; every token list of the test, the tree descent.rkt gives, or refuses at the same token. A change
;; to the language is made in both, and the test fails until they agree.
;;
;; The start rule is a single `entity`: parse.rkt splits a document into entities at the top-level
;; declaration keywords, and takes parameterized-RuleSet *definitions* apart itself (their body is
;; ANTLR token-set negation `~(...)`, which brag cannot express).
;;
;; Declaration keywords (Profile:, Parent:, …) and pure punctuation (*, =, :, ,, ->) are
;; hidden with `/` since the rule names carry their meaning; operator/flag/strength/boolean
;; keywords are KEPT because they distinguish rule variants.

entity:             alias | profile | extension | invariant | instance | valueSet
                  | codeSystem | ruleSet | mapping | logical | resource

alias:              /KW_ALIAS name /EQUAL (SEQUENCE | CODE)

profile:            /KW_PROFILE name sdMetadata+ sdRule*
extension:          /KW_EXTENSION name (sdMetadata | context)* sdRule*
logical:            /KW_LOGICAL name (sdMetadata | characteristics)* lrRule*
resource:           /KW_RESOURCE name sdMetadata* lrRule*
sdMetadata:         parent | id | title | description
sdRule:             cardRule | flagRule | valueSetRule | fixedValueRule | containsRule
                  | onlyRule | obeysRule | caretValueRule | insertRule | pathRule
lrRule:             sdRule | addElementRule | addCRElementRule

instance:           /KW_INSTANCE name instanceMetadata* instanceRule*
instanceMetadata:   instanceOf | title | description | usage
instanceRule:       fixedValueRule | insertRule | pathRule

invariant:          /KW_INVARIANT name invariantMetadata* invariantRule*
invariantMetadata:  description | expression | xpath | severity
invariantRule:      fixedValueRule | insertRule | pathRule

valueSet:           /KW_VALUESET name vsMetadata* vsRule*
vsMetadata:         id | title | description
vsRule:             vsComponent | caretValueRule | codeCaretValueRule | insertRule | codeInsertRule
codeSystem:         /KW_CODESYSTEM name csMetadata* csRule*
csMetadata:         id | title | description
csRule:             concept | codeCaretValueRule | codeInsertRule

ruleSet:            /KW_RULESET RULESET_REFERENCE ruleSetRule+
ruleSetRule:        sdRule | addElementRule | addCRElementRule | concept
                  | codeCaretValueRule | codeInsertRule | vsComponent | mappingRule

mapping:            /KW_MAPPING name mappingMetadata* mappingEntityRule*
mappingMetadata:    id | source | target | description | title
mappingEntityRule:  mappingRule | insertRule | pathRule

; METADATA FIELDS
parent:             /KW_PARENT name
id:                 /KW_ID name
title:              /KW_TITLE STRING
description:        /KW_DESCRIPTION (STRING | MULTILINE_STRING)
expression:         /KW_EXPRESSION (STRING | MULTILINE_STRING)
xpath:              /KW_XPATH STRING
severity:           /KW_SEVERITY CODE
instanceOf:         /KW_INSTANCEOF name
usage:              /KW_USAGE CODE
source:             /KW_SOURCE name
target:             /KW_TARGET (STRING | SEQUENCE)
context:            /KW_CONTEXT contextItem* lastContextItem
contextItem:        QUOTED_CONTEXT | UNQUOTED_CONTEXT
lastContextItem:    LAST_QUOTED_CONTEXT | LAST_UNQUOTED_CONTEXT
characteristics:    /KW_CHARACTERISTICS CODE_ITEM* LAST_CODE_ITEM

; RULES
cardRule:           /STAR path CARD flag*
flagRule:           /STAR path (KW_AND path)* flag+
valueSetRule:       /STAR path KW_FROM name strength?
fixedValueRule:     /STAR path /EQUAL value KW_EXACTLY?
containsRule:       /STAR path KW_CONTAINS item (KW_AND item)*
onlyRule:           /STAR path KW_ONLY targetType (KW_OR targetType)*
obeysRule:          /STAR path? KW_OBEYS name (KW_AND name)*
caretValueRule:     /STAR path? caretPath /EQUAL value
codeCaretValueRule: /STAR CODE* caretPath /EQUAL value
mappingRule:        /STAR path? /ARROW STRING (STRING | MULTILINE_STRING)? CODE?
insertRule:         /STAR path? /KW_INSERT (RULESET_REFERENCE | paramRuleSetRef)
codeInsertRule:     /STAR CODE* /KW_INSERT (RULESET_REFERENCE | paramRuleSetRef)
; SUSHI's grammar requires the short; its parser recovers from a missing one and reports it, so the
; short is optional here and fsh/lint reports it. With its short an added element is FSH.g4's rule
; as written (any targetType: a keyword too, `* x 0..1 N TU "short"` has the type TU). Without, its
; types are no keywords (elementType), so that a RuleSet's `* name 1..1 MS` is a cardRule and nothing
; else.
addCRElementRule:   /STAR path CARD flag* KW_CONTENTREFERENCE (SEQUENCE | CODE) (STRING (STRING | MULTILINE_STRING)?)?
addElementRule:     /STAR path CARD flag* targetType (/KW_OR targetType)* STRING (STRING | MULTILINE_STRING)?
                  | /STAR path CARD flag* elementType (/KW_OR elementType)*
elementType:        SEQUENCE | NUMBER | referenceType | canonical | codeableReferenceType
pathRule:           /STAR path

paramRuleSetRef:    PARAM_RULESET_REFERENCE parameter* lastParameter
parameter:          BRACKETED_PARAM | PLAIN_PARAM
lastParameter:      LAST_BRACKETED_PARAM | LAST_PLAIN_PARAM

; VALUESET COMPONENTS
vsComponent:        /STAR (KW_INCLUDE | KW_EXCLUDE)? (vsConceptComponent | vsFilterComponent)
vsConceptComponent: code vsComponentFrom?
vsFilterComponent:  KW_CODES vsComponentFrom (KW_WHERE vsFilterList)?
vsComponentFrom:    KW_FROM (vsFromSystem (KW_AND vsFromValueset)? | vsFromValueset (KW_AND vsFromSystem)?)
vsFromSystem:       KW_SYSTEM name
vsFromValueset:     KW_VSREFERENCE name (KW_AND name)*
vsFilterList:       vsFilterDefinition (KW_AND vsFilterDefinition)*
vsFilterDefinition: name vsFilterOperator vsFilterValue?
vsFilterOperator:   EQUAL | SEQUENCE
vsFilterValue:      code | bool | REGEX | STRING

; MISC
name:               SEQUENCE | NUMBER | DATETIME | TIME | mostAlphaKeywords
path:               SEQUENCE | NUMBER | DATETIME | TIME | mostAlphaKeywords
caretPath:          CARET_SEQUENCE
flag:               KW_MOD | KW_MS | KW_SU | KW_TU | KW_NORMATIVE | KW_DRAFT
strength:           KW_EXAMPLE | KW_PREFERRED | KW_EXTENSIBLE | KW_REQUIRED
value:              STRING | MULTILINE_STRING | NUMBER | DATETIME | TIME | reference
                  | canonical | code | quantity | ratio | bool | name
item:               name (KW_NAMED name)? CARD flag*
code:               CODE STRING?
concept:            /STAR CODE+ STRING? (STRING | MULTILINE_STRING)?
quantity:           NUMBER? (UNIT | CODE) STRING?
ratio:              ratioPart /COLON ratioPart
reference:          REFERENCE STRING?
referenceType:      REFERENCE
codeableReferenceType: CODEABLE_REFERENCE
canonical:          CANONICAL
ratioPart:          NUMBER | quantity
bool:               KW_TRUE | KW_FALSE
targetType:         name | referenceType | canonical | codeableReferenceType
@mostAlphaKeywords: KW_MS | KW_SU | KW_TU | KW_NORMATIVE | KW_DRAFT | KW_FROM | KW_CONTAINS
                  | KW_NAMED | KW_AND | KW_ONLY | KW_OR | KW_OBEYS | KW_TRUE | KW_FALSE
                  | KW_INCLUDE | KW_EXCLUDE | KW_CODES | KW_WHERE | KW_VSREFERENCE
                  | KW_SYSTEM | KW_CONTENTREFERENCE
