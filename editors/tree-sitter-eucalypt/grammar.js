/// <reference types="tree-sitter-cli/dsl" />
// @ts-check

/**
 * Tree-sitter grammar for Eucalypt
 *
 * Eucalypt is a functional language for generating, templating, and
 * rendering structured data formats (YAML, JSON, TOML).
 */

// The characters of an operator, as the Rowan lexer reads them (is_oper_start
// and is_oper_continuation in src/syntax/rowan/lex.rs). They follow Unicode
// general categories, so they are generated from the lexer's own predicates,
// as the tables in src/scanner.c are. Brackets such as ⟦ ⟧ are not among
// them; the bracket_expr rule handles those.
//
// BEGIN GENERATED OPERATOR CHARACTERS
// Generated from src/scanner.c's tables by
// tests/tree_sitter_scanner_tables_test.rs. Do not edit: regenerate with
//   EU_UPDATE_SCANNER_TABLES=1 cargo test --test tree_sitter_scanner_tables_test
const OPERATOR_START = [
  '\\u{0021}\\u{0025}-\\u{0026}\\u{002A}-\\u{002B}\\u{002D}-\\u{002F}',
  '\\u{003B}-\\u{003E}\\u{0040}\\u{005C}\\u{005E}',
  '\\u{007C}\\u{007E}\\u{00A1}-\\u{00A9}\\u{00AC}',
  '\\u{00AE}-\\u{00B1}\\u{00B4}\\u{00B6}-\\u{00B8}\\u{00BF}',
  '\\u{00D7}\\u{00F7}\\u{02C2}-\\u{02C5}\\u{02D2}-\\u{02DF}',
  '\\u{02E5}-\\u{02EB}\\u{02ED}\\u{02EF}-\\u{02FF}\\u{0375}',
  '\\u{037E}\\u{0384}-\\u{0385}\\u{0387}\\u{03F6}',
  '\\u{0482}\\u{055A}-\\u{055F}\\u{0589}-\\u{058A}\\u{058D}-\\u{058F}',
  '\\u{05BE}\\u{05C0}\\u{05C3}\\u{05C6}',
  '\\u{05F3}-\\u{05F4}\\u{0606}-\\u{060F}\\u{061B}\\u{061D}-\\u{061F}',
  '\\u{066A}-\\u{066D}\\u{06D4}\\u{06DE}\\u{06E9}',
  '\\u{06FD}-\\u{06FE}\\u{0700}-\\u{070D}\\u{07F6}-\\u{07F9}\\u{07FE}-\\u{07FF}',
  '\\u{0830}-\\u{083E}\\u{085E}\\u{0888}\\u{0964}-\\u{0965}',
  '\\u{0970}\\u{09F2}-\\u{09F3}\\u{09FA}-\\u{09FB}\\u{09FD}',
  '\\u{0A76}\\u{0AF0}-\\u{0AF1}\\u{0B70}\\u{0BF3}-\\u{0BFA}',
  '\\u{0C77}\\u{0C7F}\\u{0C84}\\u{0D4F}',
  '\\u{0D79}\\u{0DF4}\\u{0E3F}\\u{0E4F}',
  '\\u{0E5A}-\\u{0E5B}\\u{0F01}-\\u{0F17}\\u{0F1A}-\\u{0F1F}\\u{0F34}',
  '\\u{0F36}\\u{0F38}\\u{0F85}\\u{0FBE}-\\u{0FC5}',
  '\\u{0FC7}-\\u{0FCC}\\u{0FCE}-\\u{0FDA}\\u{104A}-\\u{104F}\\u{109E}-\\u{109F}',
  '\\u{10FB}\\u{1360}-\\u{1368}\\u{1390}-\\u{1399}\\u{1400}',
  '\\u{166D}-\\u{166E}\\u{16EB}-\\u{16ED}\\u{1735}-\\u{1736}\\u{17D4}-\\u{17D6}',
  '\\u{17D8}-\\u{17DB}\\u{1800}-\\u{180A}\\u{1940}\\u{1944}-\\u{1945}',
  '\\u{19DE}-\\u{19FF}\\u{1A1E}-\\u{1A1F}\\u{1AA0}-\\u{1AA6}\\u{1AA8}-\\u{1AAD}',
  '\\u{1B4E}-\\u{1B4F}\\u{1B5A}-\\u{1B6A}\\u{1B74}-\\u{1B7F}\\u{1BFC}-\\u{1BFF}',
  '\\u{1C3B}-\\u{1C3F}\\u{1C7E}-\\u{1C7F}\\u{1CC0}-\\u{1CC7}\\u{1CD3}',
  '\\u{1FBD}\\u{1FBF}-\\u{1FC1}\\u{1FCD}-\\u{1FCF}\\u{1FDD}-\\u{1FDF}',
  '\\u{1FED}-\\u{1FEF}\\u{1FFD}-\\u{1FFE}\\u{2010}-\\u{2017}\\u{2020}-\\u{2021}',
  '\\u{2023}-\\u{2027}\\u{2030}-\\u{2038}\\u{203B}-\\u{2044}\\u{2047}-\\u{205E}',
  '\\u{207A}-\\u{207C}\\u{208A}-\\u{208C}\\u{20A0}-\\u{20C0}\\u{2100}-\\u{2101}',
  '\\u{2103}-\\u{2106}\\u{2108}-\\u{2109}\\u{2114}\\u{2116}-\\u{2118}',
  '\\u{211E}-\\u{2123}\\u{2125}\\u{2127}\\u{2129}',
  '\\u{212E}\\u{213A}-\\u{213B}\\u{2140}-\\u{2144}\\u{214A}-\\u{214D}',
  '\\u{214F}\\u{218A}-\\u{218B}\\u{2190}-\\u{2307}\\u{230C}-\\u{2328}',
  '\\u{232B}-\\u{2429}\\u{2440}-\\u{244A}\\u{249C}-\\u{24B5}\\u{2500}-\\u{2767}',
  '\\u{2794}-\\u{27C4}\\u{27C7}-\\u{27E5}\\u{27F0}-\\u{2982}\\u{2999}-\\u{29D7}',
  '\\u{29DC}-\\u{29FB}\\u{29FE}-\\u{2B73}\\u{2B76}-\\u{2B95}\\u{2B97}-\\u{2BFF}',
  '\\u{2CE5}-\\u{2CEA}\\u{2CF9}-\\u{2CFC}\\u{2CFE}-\\u{2CFF}\\u{2D70}',
  '\\u{2E00}-\\u{2E01}\\u{2E06}-\\u{2E08}\\u{2E0B}\\u{2E0E}-\\u{2E1B}',
  '\\u{2E1E}-\\u{2E1F}\\u{2E2A}-\\u{2E2E}\\u{2E30}-\\u{2E41}\\u{2E43}-\\u{2E54}',
  '\\u{2E5D}\\u{2E80}-\\u{2E99}\\u{2E9B}-\\u{2EF3}\\u{2F00}-\\u{2FD5}',
  '\\u{2FF0}-\\u{2FFF}\\u{3001}-\\u{3004}\\u{3012}-\\u{3013}\\u{301C}',
  '\\u{3020}\\u{3030}\\u{3036}-\\u{3037}\\u{303D}-\\u{303F}',
  '\\u{309B}-\\u{309C}\\u{30A0}\\u{30FB}\\u{3190}-\\u{3191}',
  '\\u{3196}-\\u{319F}\\u{31C0}-\\u{31E5}\\u{31EF}\\u{3200}-\\u{321E}',
  '\\u{322A}-\\u{3247}\\u{3250}\\u{3260}-\\u{327F}\\u{328A}-\\u{32B0}',
  '\\u{32C0}-\\u{33FF}\\u{4DC0}-\\u{4DFF}\\u{A490}-\\u{A4C6}\\u{A4FE}-\\u{A4FF}',
  '\\u{A60D}-\\u{A60F}\\u{A673}\\u{A67E}\\u{A6F2}-\\u{A6F7}',
  '\\u{A700}-\\u{A716}\\u{A720}-\\u{A721}\\u{A789}-\\u{A78A}\\u{A828}-\\u{A82B}',
  '\\u{A836}-\\u{A839}\\u{A874}-\\u{A877}\\u{A8CE}-\\u{A8CF}\\u{A8F8}-\\u{A8FA}',
  '\\u{A8FC}\\u{A92E}-\\u{A92F}\\u{A95F}\\u{A9C1}-\\u{A9CD}',
  '\\u{A9DE}-\\u{A9DF}\\u{AA5C}-\\u{AA5F}\\u{AA77}-\\u{AA79}\\u{AADE}-\\u{AADF}',
  '\\u{AAF0}-\\u{AAF1}\\u{AB5B}\\u{AB6A}-\\u{AB6B}\\u{ABEB}',
  '\\u{FB29}\\u{FBB2}-\\u{FBC2}\\u{FD40}-\\u{FD4F}\\u{FDCF}',
  '\\u{FDFC}-\\u{FDFF}\\u{FE10}-\\u{FE16}\\u{FE19}\\u{FE30}-\\u{FE34}',
  '\\u{FE45}-\\u{FE46}\\u{FE49}-\\u{FE52}\\u{FE54}-\\u{FE58}\\u{FE5F}-\\u{FE66}',
  '\\u{FE68}-\\u{FE6B}\\u{FF01}-\\u{FF07}\\u{FF0A}-\\u{FF0F}\\u{FF1A}-\\u{FF20}',
  '\\u{FF3C}\\u{FF3E}-\\u{FF40}\\u{FF5C}\\u{FF5E}',
  '\\u{FF61}\\u{FF64}-\\u{FF65}\\u{FFE0}-\\u{FFE6}\\u{FFE8}-\\u{FFEE}',
  '\\u{FFFC}-\\u{FFFD}\\u{10100}-\\u{10102}\\u{10137}-\\u{1013F}\\u{10179}-\\u{10189}',
  '\\u{1018C}-\\u{1018E}\\u{10190}-\\u{1019C}\\u{101A0}\\u{101D0}-\\u{101FC}',
  '\\u{1039F}\\u{103D0}\\u{1056F}\\u{10857}',
  '\\u{10877}-\\u{10878}\\u{1091F}\\u{1093F}\\u{10A50}-\\u{10A58}',
  '\\u{10A7F}\\u{10AC8}\\u{10AF0}-\\u{10AF6}\\u{10B39}-\\u{10B3F}',
  '\\u{10B99}-\\u{10B9C}\\u{10D6E}\\u{10D8E}-\\u{10D8F}\\u{10EAD}',
  '\\u{10F55}-\\u{10F59}\\u{10F86}-\\u{10F89}\\u{11047}-\\u{1104D}\\u{110BB}-\\u{110BC}',
  '\\u{110BE}-\\u{110C1}\\u{11140}-\\u{11143}\\u{11174}-\\u{11175}\\u{111C5}-\\u{111C8}',
  '\\u{111CD}\\u{111DB}\\u{111DD}-\\u{111DF}\\u{11238}-\\u{1123D}',
  '\\u{112A9}\\u{113D4}-\\u{113D5}\\u{113D7}-\\u{113D8}\\u{1144B}-\\u{1144F}',
  '\\u{1145A}-\\u{1145B}\\u{1145D}\\u{114C6}\\u{115C1}-\\u{115D7}',
  '\\u{11641}-\\u{11643}\\u{11660}-\\u{1166C}\\u{116B9}\\u{1173C}-\\u{1173F}',
  '\\u{1183B}\\u{11944}-\\u{11946}\\u{119E2}\\u{11A3F}-\\u{11A46}',
  '\\u{11A9A}-\\u{11A9C}\\u{11A9E}-\\u{11AA2}\\u{11B00}-\\u{11B09}\\u{11BE1}',
  '\\u{11C41}-\\u{11C45}\\u{11C70}-\\u{11C71}\\u{11EF7}-\\u{11EF8}\\u{11F43}-\\u{11F4F}',
  '\\u{11FD5}-\\u{11FF1}\\u{11FFF}\\u{12470}-\\u{12474}\\u{12FF1}-\\u{12FF2}',
  '\\u{16A6E}-\\u{16A6F}\\u{16AF5}\\u{16B37}-\\u{16B3F}\\u{16B44}-\\u{16B45}',
  '\\u{16D6D}-\\u{16D6F}\\u{16E97}-\\u{16E9A}\\u{16FE2}\\u{1BC9C}',
  '\\u{1BC9F}\\u{1CC00}-\\u{1CCEF}\\u{1CD00}-\\u{1CEB3}\\u{1CF50}-\\u{1CFC3}',
  '\\u{1D000}-\\u{1D0F5}\\u{1D100}-\\u{1D126}\\u{1D129}-\\u{1D164}\\u{1D16A}-\\u{1D16C}',
  '\\u{1D183}-\\u{1D184}\\u{1D18C}-\\u{1D1A9}\\u{1D1AE}-\\u{1D1EA}\\u{1D200}-\\u{1D241}',
  '\\u{1D245}\\u{1D300}-\\u{1D356}\\u{1D6C1}\\u{1D6DB}',
  '\\u{1D6FB}\\u{1D715}\\u{1D735}\\u{1D74F}',
  '\\u{1D76F}\\u{1D789}\\u{1D7A9}\\u{1D7C3}',
  '\\u{1D800}-\\u{1D9FF}\\u{1DA37}-\\u{1DA3A}\\u{1DA6D}-\\u{1DA74}\\u{1DA76}-\\u{1DA83}',
  '\\u{1DA85}-\\u{1DA8B}\\u{1E14F}\\u{1E2FF}\\u{1E5FF}',
  '\\u{1E95E}-\\u{1E95F}\\u{1ECAC}\\u{1ECB0}\\u{1ED2E}',
  '\\u{1EEF0}-\\u{1EEF1}\\u{1F000}-\\u{1F02B}\\u{1F030}-\\u{1F093}\\u{1F0A0}-\\u{1F0AE}',
  '\\u{1F0B1}-\\u{1F0BF}\\u{1F0C1}-\\u{1F0CF}\\u{1F0D1}-\\u{1F0F5}\\u{1F10D}-\\u{1F12F}',
  '\\u{1F14A}-\\u{1F14F}\\u{1F16A}-\\u{1F16F}\\u{1F18A}-\\u{1F1AD}\\u{1F1E6}-\\u{1F202}',
  '\\u{1F210}-\\u{1F23B}\\u{1F240}-\\u{1F248}\\u{1F250}-\\u{1F251}\\u{1F260}-\\u{1F265}',
  '\\u{1F300}-\\u{1F6D7}\\u{1F6DC}-\\u{1F6EC}\\u{1F6F0}-\\u{1F6FC}\\u{1F700}-\\u{1F776}',
  '\\u{1F77B}-\\u{1F7D9}\\u{1F7E0}-\\u{1F7EB}\\u{1F7F0}\\u{1F800}-\\u{1F80B}',
  '\\u{1F810}-\\u{1F847}\\u{1F850}-\\u{1F859}\\u{1F860}-\\u{1F887}\\u{1F890}-\\u{1F8AD}',
  '\\u{1F8B0}-\\u{1F8BB}\\u{1F8C0}-\\u{1F8C1}\\u{1F900}-\\u{1FA53}\\u{1FA60}-\\u{1FA6D}',
  '\\u{1FA70}-\\u{1FA7C}\\u{1FA80}-\\u{1FA89}\\u{1FA8F}-\\u{1FAC6}\\u{1FACE}-\\u{1FADC}',
  '\\u{1FADF}-\\u{1FAE9}\\u{1FAF0}-\\u{1FAF8}\\u{1FB00}-\\u{1FB92}\\u{1FB94}-\\u{1FBEF}',
].join('');
const OPERATOR_CONT = [
  '\\u{0021}\\u{0023}-\\u{0026}\\u{002A}-\\u{002B}\\u{002D}-\\u{002F}',
  '\\u{003B}-\\u{0040}\\u{005C}\\u{005E}\\u{0060}',
  '\\u{007C}\\u{007E}\\u{00A1}-\\u{00A9}\\u{00AC}',
  '\\u{00AE}-\\u{00B1}\\u{00B4}\\u{00B6}-\\u{00B8}\\u{00BF}',
  '\\u{00D7}\\u{00F7}\\u{02C2}-\\u{02C5}\\u{02D2}-\\u{02DF}',
  '\\u{02E5}-\\u{02EB}\\u{02ED}\\u{02EF}-\\u{02FF}\\u{0375}',
  '\\u{037E}\\u{0384}-\\u{0385}\\u{0387}\\u{03F6}',
  '\\u{0482}\\u{055A}-\\u{055F}\\u{0589}-\\u{058A}\\u{058D}-\\u{058F}',
  '\\u{05BE}\\u{05C0}\\u{05C3}\\u{05C6}',
  '\\u{05F3}-\\u{05F4}\\u{0606}-\\u{060F}\\u{061B}\\u{061D}-\\u{061F}',
  '\\u{066A}-\\u{066D}\\u{06D4}\\u{06DE}\\u{06E9}',
  '\\u{06FD}-\\u{06FE}\\u{0700}-\\u{070D}\\u{07F6}-\\u{07F9}\\u{07FE}-\\u{07FF}',
  '\\u{0830}-\\u{083E}\\u{085E}\\u{0888}\\u{0964}-\\u{0965}',
  '\\u{0970}\\u{09F2}-\\u{09F3}\\u{09FA}-\\u{09FB}\\u{09FD}',
  '\\u{0A76}\\u{0AF0}-\\u{0AF1}\\u{0B70}\\u{0BF3}-\\u{0BFA}',
  '\\u{0C77}\\u{0C7F}\\u{0C84}\\u{0D4F}',
  '\\u{0D79}\\u{0DF4}\\u{0E3F}\\u{0E4F}',
  '\\u{0E5A}-\\u{0E5B}\\u{0F01}-\\u{0F17}\\u{0F1A}-\\u{0F1F}\\u{0F34}',
  '\\u{0F36}\\u{0F38}\\u{0F85}\\u{0FBE}-\\u{0FC5}',
  '\\u{0FC7}-\\u{0FCC}\\u{0FCE}-\\u{0FDA}\\u{104A}-\\u{104F}\\u{109E}-\\u{109F}',
  '\\u{10FB}\\u{1360}-\\u{1368}\\u{1390}-\\u{1399}\\u{1400}',
  '\\u{166D}-\\u{166E}\\u{16EB}-\\u{16ED}\\u{1735}-\\u{1736}\\u{17D4}-\\u{17D6}',
  '\\u{17D8}-\\u{17DB}\\u{1800}-\\u{180A}\\u{1940}\\u{1944}-\\u{1945}',
  '\\u{19DE}-\\u{19FF}\\u{1A1E}-\\u{1A1F}\\u{1AA0}-\\u{1AA6}\\u{1AA8}-\\u{1AAD}',
  '\\u{1B4E}-\\u{1B4F}\\u{1B5A}-\\u{1B6A}\\u{1B74}-\\u{1B7F}\\u{1BFC}-\\u{1BFF}',
  '\\u{1C3B}-\\u{1C3F}\\u{1C7E}-\\u{1C7F}\\u{1CC0}-\\u{1CC7}\\u{1CD3}',
  '\\u{1FBD}\\u{1FBF}-\\u{1FC1}\\u{1FCD}-\\u{1FCF}\\u{1FDD}-\\u{1FDF}',
  '\\u{1FED}-\\u{1FEF}\\u{1FFD}-\\u{1FFE}\\u{2010}-\\u{2017}\\u{2020}-\\u{2027}',
  '\\u{2030}-\\u{2038}\\u{203B}-\\u{2044}\\u{2047}-\\u{205E}\\u{207A}-\\u{207C}',
  '\\u{208A}-\\u{208C}\\u{20A0}-\\u{20C0}\\u{2100}-\\u{2101}\\u{2103}-\\u{2106}',
  '\\u{2108}-\\u{2109}\\u{2114}\\u{2116}-\\u{2118}\\u{211E}-\\u{2123}',
  '\\u{2125}\\u{2127}\\u{2129}\\u{212E}',
  '\\u{213A}-\\u{213B}\\u{2140}-\\u{2144}\\u{214A}-\\u{214D}\\u{214F}',
  '\\u{218A}-\\u{218B}\\u{2190}-\\u{2307}\\u{230C}-\\u{2328}\\u{232B}-\\u{2429}',
  '\\u{2440}-\\u{244A}\\u{249C}-\\u{24E9}\\u{2500}-\\u{2767}\\u{2794}-\\u{27C4}',
  '\\u{27C7}-\\u{27E5}\\u{27F0}-\\u{2982}\\u{2999}-\\u{29D7}\\u{29DC}-\\u{29FB}',
  '\\u{29FE}-\\u{2B73}\\u{2B76}-\\u{2B95}\\u{2B97}-\\u{2BFF}\\u{2CE5}-\\u{2CEA}',
  '\\u{2CF9}-\\u{2CFC}\\u{2CFE}-\\u{2CFF}\\u{2D70}\\u{2E00}-\\u{2E01}',
  '\\u{2E06}-\\u{2E08}\\u{2E0B}\\u{2E0E}-\\u{2E1B}\\u{2E1E}-\\u{2E1F}',
  '\\u{2E2A}-\\u{2E2E}\\u{2E30}-\\u{2E41}\\u{2E43}-\\u{2E54}\\u{2E5D}',
  '\\u{2E80}-\\u{2E99}\\u{2E9B}-\\u{2EF3}\\u{2F00}-\\u{2FD5}\\u{2FF0}-\\u{2FFF}',
  '\\u{3001}-\\u{3004}\\u{3012}-\\u{3013}\\u{301C}\\u{3020}',
  '\\u{3030}\\u{3036}-\\u{3037}\\u{303D}-\\u{303F}\\u{309B}-\\u{309C}',
  '\\u{30A0}\\u{30FB}\\u{3190}-\\u{3191}\\u{3196}-\\u{319F}',
  '\\u{31C0}-\\u{31E5}\\u{31EF}\\u{3200}-\\u{321E}\\u{322A}-\\u{3247}',
  '\\u{3250}\\u{3260}-\\u{327F}\\u{328A}-\\u{32B0}\\u{32C0}-\\u{33FF}',
  '\\u{4DC0}-\\u{4DFF}\\u{A490}-\\u{A4C6}\\u{A4FE}-\\u{A4FF}\\u{A60D}-\\u{A60F}',
  '\\u{A673}\\u{A67E}\\u{A6F2}-\\u{A6F7}\\u{A700}-\\u{A716}',
  '\\u{A720}-\\u{A721}\\u{A789}-\\u{A78A}\\u{A828}-\\u{A82B}\\u{A836}-\\u{A839}',
  '\\u{A874}-\\u{A877}\\u{A8CE}-\\u{A8CF}\\u{A8F8}-\\u{A8FA}\\u{A8FC}',
  '\\u{A92E}-\\u{A92F}\\u{A95F}\\u{A9C1}-\\u{A9CD}\\u{A9DE}-\\u{A9DF}',
  '\\u{AA5C}-\\u{AA5F}\\u{AA77}-\\u{AA79}\\u{AADE}-\\u{AADF}\\u{AAF0}-\\u{AAF1}',
  '\\u{AB5B}\\u{AB6A}-\\u{AB6B}\\u{ABEB}\\u{FB29}',
  '\\u{FBB2}-\\u{FBC2}\\u{FD40}-\\u{FD4F}\\u{FDCF}\\u{FDFC}-\\u{FDFF}',
  '\\u{FE10}-\\u{FE16}\\u{FE19}\\u{FE30}-\\u{FE34}\\u{FE45}-\\u{FE46}',
  '\\u{FE49}-\\u{FE52}\\u{FE54}-\\u{FE58}\\u{FE5F}-\\u{FE66}\\u{FE68}-\\u{FE6B}',
  '\\u{FF01}-\\u{FF07}\\u{FF0A}-\\u{FF0F}\\u{FF1A}-\\u{FF20}\\u{FF3C}',
  '\\u{FF3E}-\\u{FF40}\\u{FF5C}\\u{FF5E}\\u{FF61}',
  '\\u{FF64}-\\u{FF65}\\u{FFE0}-\\u{FFE6}\\u{FFE8}-\\u{FFEE}\\u{FFFC}-\\u{FFFD}',
  '\\u{10100}-\\u{10102}\\u{10137}-\\u{1013F}\\u{10179}-\\u{10189}\\u{1018C}-\\u{1018E}',
  '\\u{10190}-\\u{1019C}\\u{101A0}\\u{101D0}-\\u{101FC}\\u{1039F}',
  '\\u{103D0}\\u{1056F}\\u{10857}\\u{10877}-\\u{10878}',
  '\\u{1091F}\\u{1093F}\\u{10A50}-\\u{10A58}\\u{10A7F}',
  '\\u{10AC8}\\u{10AF0}-\\u{10AF6}\\u{10B39}-\\u{10B3F}\\u{10B99}-\\u{10B9C}',
  '\\u{10D6E}\\u{10D8E}-\\u{10D8F}\\u{10EAD}\\u{10F55}-\\u{10F59}',
  '\\u{10F86}-\\u{10F89}\\u{11047}-\\u{1104D}\\u{110BB}-\\u{110BC}\\u{110BE}-\\u{110C1}',
  '\\u{11140}-\\u{11143}\\u{11174}-\\u{11175}\\u{111C5}-\\u{111C8}\\u{111CD}',
  '\\u{111DB}\\u{111DD}-\\u{111DF}\\u{11238}-\\u{1123D}\\u{112A9}',
  '\\u{113D4}-\\u{113D5}\\u{113D7}-\\u{113D8}\\u{1144B}-\\u{1144F}\\u{1145A}-\\u{1145B}',
  '\\u{1145D}\\u{114C6}\\u{115C1}-\\u{115D7}\\u{11641}-\\u{11643}',
  '\\u{11660}-\\u{1166C}\\u{116B9}\\u{1173C}-\\u{1173F}\\u{1183B}',
  '\\u{11944}-\\u{11946}\\u{119E2}\\u{11A3F}-\\u{11A46}\\u{11A9A}-\\u{11A9C}',
  '\\u{11A9E}-\\u{11AA2}\\u{11B00}-\\u{11B09}\\u{11BE1}\\u{11C41}-\\u{11C45}',
  '\\u{11C70}-\\u{11C71}\\u{11EF7}-\\u{11EF8}\\u{11F43}-\\u{11F4F}\\u{11FD5}-\\u{11FF1}',
  '\\u{11FFF}\\u{12470}-\\u{12474}\\u{12FF1}-\\u{12FF2}\\u{16A6E}-\\u{16A6F}',
  '\\u{16AF5}\\u{16B37}-\\u{16B3F}\\u{16B44}-\\u{16B45}\\u{16D6D}-\\u{16D6F}',
  '\\u{16E97}-\\u{16E9A}\\u{16FE2}\\u{1BC9C}\\u{1BC9F}',
  '\\u{1CC00}-\\u{1CCEF}\\u{1CD00}-\\u{1CEB3}\\u{1CF50}-\\u{1CFC3}\\u{1D000}-\\u{1D0F5}',
  '\\u{1D100}-\\u{1D126}\\u{1D129}-\\u{1D164}\\u{1D16A}-\\u{1D16C}\\u{1D183}-\\u{1D184}',
  '\\u{1D18C}-\\u{1D1A9}\\u{1D1AE}-\\u{1D1EA}\\u{1D200}-\\u{1D241}\\u{1D245}',
  '\\u{1D300}-\\u{1D356}\\u{1D6C1}\\u{1D6DB}\\u{1D6FB}',
  '\\u{1D715}\\u{1D735}\\u{1D74F}\\u{1D76F}',
  '\\u{1D789}\\u{1D7A9}\\u{1D7C3}\\u{1D800}-\\u{1D9FF}',
  '\\u{1DA37}-\\u{1DA3A}\\u{1DA6D}-\\u{1DA74}\\u{1DA76}-\\u{1DA83}\\u{1DA85}-\\u{1DA8B}',
  '\\u{1E14F}\\u{1E2FF}\\u{1E5FF}\\u{1E95E}-\\u{1E95F}',
  '\\u{1ECAC}\\u{1ECB0}\\u{1ED2E}\\u{1EEF0}-\\u{1EEF1}',
  '\\u{1F000}-\\u{1F02B}\\u{1F030}-\\u{1F093}\\u{1F0A0}-\\u{1F0AE}\\u{1F0B1}-\\u{1F0BF}',
  '\\u{1F0C1}-\\u{1F0CF}\\u{1F0D1}-\\u{1F0F5}\\u{1F10D}-\\u{1F1AD}\\u{1F1E6}-\\u{1F202}',
  '\\u{1F210}-\\u{1F23B}\\u{1F240}-\\u{1F248}\\u{1F250}-\\u{1F251}\\u{1F260}-\\u{1F265}',
  '\\u{1F300}-\\u{1F6D7}\\u{1F6DC}-\\u{1F6EC}\\u{1F6F0}-\\u{1F6FC}\\u{1F700}-\\u{1F776}',
  '\\u{1F77B}-\\u{1F7D9}\\u{1F7E0}-\\u{1F7EB}\\u{1F7F0}\\u{1F800}-\\u{1F80B}',
  '\\u{1F810}-\\u{1F847}\\u{1F850}-\\u{1F859}\\u{1F860}-\\u{1F887}\\u{1F890}-\\u{1F8AD}',
  '\\u{1F8B0}-\\u{1F8BB}\\u{1F8C0}-\\u{1F8C1}\\u{1F900}-\\u{1FA53}\\u{1FA60}-\\u{1FA6D}',
  '\\u{1FA70}-\\u{1FA7C}\\u{1FA80}-\\u{1FA89}\\u{1FA8F}-\\u{1FAC6}\\u{1FACE}-\\u{1FADC}',
  '\\u{1FADF}-\\u{1FAE9}\\u{1FAF0}-\\u{1FAF8}\\u{1FB00}-\\u{1FB92}\\u{1FB94}-\\u{1FBEF}',
].join('');
// END GENERATED OPERATOR CHARACTERS
const OPERATOR_RE = new RegExp(`[${OPERATOR_START}][${OPERATOR_CONT}]*`, 'u');

// Unicode idiot bracket open characters (must match brackets.rs BUILTIN_BRACKET_PAIRS).
//
// NOTE ON BRACKET DETECTION LIMITATIONS:
// The Rust parser uses dynamic Unicode Ps/Pe category detection, meaning any
// Unicode bracket pair (Open/Close punctuation categories) works automatically.
// This tree-sitter grammar hardcodes specific pairs instead.  To add a new
// bracket pair, add the open character to BRACKET_OPEN_RE and the corresponding
// close character to BRACKET_CLOSE_RE, then regenerate parser.c with
// `npm run build`.
const BRACKET_OPEN_RE = /[⟦⟨⟪⌈⌊⦃⦇⦉«‹【〔〖〘〚]/;
const BRACKET_CLOSE_RE = /[⟧⟩⟫⌉⌋⦄⦈⦊»›】〕〗〙〛]/;

// Identifiers, as the Rowan lexer reads them (is_normal_start and
// is_normal_continuation in src/syntax/rowan/lex.rs): a start of • $ ? _ or
// any alphabetic character, then any of $ ? _ ! - * or any alphanumeric
// character. Rust's char::is_alphabetic is the Unicode Alphabetic property
// and is_alphanumeric adds the Numeric categories (N*). • only starts an
// identifier: x•y is x followed by the anaphor-like name •y.
const IDENTIFIER_RE = /[•$?_\p{Alphabetic}][$?_!*\-\p{Alphabetic}\p{N}]*/;

module.exports = grammar({
  name: 'eucalypt',

  extras: $ => [
    /\s+/,
    $.comment,
  ],

  externals: $ => [
    $._declaration_end,
  ],

  word: $ => $.identifier,

  conflicts: $ => [
    [$.declaration_head, $.name],
    [$.operator_declaration, $.soup],
    [$.soup],
    // A bracket-pair declaration head (_bracket_head) reads like a bracket
    // expression until its ':' (⟦ x ⟧, ⟦ [{m}] ⟧, (⟦{}⟧)), so its
    // patterns fork against the expression rules they resemble (eu-jd7l4).
    [$._bracket_param, $.name],
    // A plain or quoted name in a parameter or operator-operand position
    // reads like a name in an expression until the head's ':' (eu-aejhk).
    // _bracket_param lists identifier and quoted_identifier directly and
    // is covered by the [_bracket_param, name] conflict above.
    [$._name, $.name],
    [$.operator_declaration, $.block],
    // A pattern as a declaration's head reads like an expression, a block's
    // first declaration or a parameter until the ':' after it.
    [$._head_block_pattern, $.block],
    [$._head_block_pattern, $.block_pattern],
    [$._head_block_pattern, $.block_pattern, $.block],
    [$._head_part, $._param],
    [$.declaration_head, $._name],
    [$.declaration_head, $._name, $.block_pattern_field],
    [$._bracket_block_soup, $._element],
  ],

  rules: {
    // Top-level: a unit is optionally a block (test metadata) followed by declarations
    // Some test files start with a bare block for metadata
    source_file: $ => seq(
      optional($.unit_metadata),
      repeat($.declaration),
    ),

    // Some files have no top-level declarations at all — just a bare
    // expression (soup), of which a single string literal (aliased to
    // docstring, for highlighting — see queries/highlights.scm) and a bare
    // block (test metadata) are the common cases, but ANY soup is valid
    // here: the Rowan parser treats a unit with no leading `name:` as a
    // whole as bare BLOCK_META wrapping an arbitrary soup (confirmed via
    // `eu dump ast`), not just block/string. This also covers block-dot
    // access at the top level, e.g. `{ :for x: 42 }.(x)`, where the block
    // is only the FIRST soup element, followed by `.` and a paren_expr.
    unit_metadata: $ => choice(
      alias($.string, $.docstring),    // Documentation string
      alias($.c_string, $.docstring),  // Documentation c-string
      alias($.r_string, $.docstring),  // Documentation r-string
      // A bare block, optionally followed by more soup content (e.g.
      // block-dot access at the top level: `{ :for x: 42 }.(x)`, where the
      // block is only the FIRST element of the unit's soup, followed by
      // the `.` operator and a paren_expr). Scoped to require the unit to
      // START with `{` specifically, rather than allowing an arbitrary
      // soup here — a fully general top-level soup collides with
      // `repeat($.declaration)` (e.g. `f(x): x` gets misparsed as a
      // 2-element soup, application "f(x)" then symbol literal ": x")
      // since that ambiguity isn't flagged as a real GLR conflict by the
      // generator and silently resolves the wrong way.
      prec.right(seq(
        $.block,
        repeat(choice($._element, $.operator)),
        optional($._declaration_end),
      )),
    ),

    // Comments start with # and go to end of line
    comment: $ => /#[^\n\r]*/,

    // === Declarations ===

    declaration: $ => prec.right(seq(
      optional($.metadata),
      $.declaration_head,
      ':',
      optional($.soup),
      optional($._declaration_end),
    )),

    // Metadata: backtick followed by expression
    metadata: $ => seq(
      '`',
      $._meta_value,
    ),

    _meta_value: $ => choice(
      alias($.string, $.docstring),
      alias($.c_string, $.docstring),
      alias($.r_string, $.docstring),
      $.symbol,
      $.block,
    ),

    // Declaration head: the part before the colon
    declaration_head: $ => choice(
      // Simple property: name (identifier or quoted)
      $.identifier,
      $.quoted_identifier,
      // Function: name(params) — params may include destructuring patterns
      seq(choice($.identifier, $.quoted_identifier), $.parameter_list),
      // Juxtaposed destructuring definitions:
      //   f{x y}: ...  — single block-destructured parameter (sugar for f({x y}): ...)
      //   f[x, y]: ... — single list-destructured parameter (sugar for f([x, y]): ...)
      //   f[h : t]: ... — single cons-destructured parameter (sugar for f([h : t]): ...)
      seq(choice($.identifier, $.quoted_identifier), $.block_param),
      seq(choice($.identifier, $.quoted_identifier), $.list_param),
      // Operator declarations in parentheses
      $.operator_declaration,
      // Bracket-pair ("idiot bracket") declarations: ⟦ x ⟧: x declares the
      // ⟦⟧ bracket pair as a function of x (audit report §2.3). The
      // parameter is a pattern (see _bracket_head), or a single block, as
      // in the monad marker ⟦{}⟧: { :monad ... } (_bracket_block_head).
      alias($._bracket_head, $.bracket_expr),
      alias($._bracket_block_head, $.bracket_expr),
      // A pattern that takes the value apart, with the patterns that
      // parameters have: [a, b]: e, [h : t]: e, {x y: [z]}: e
      $._pattern_head,
    ),

    // The patterns that parameters have (block_pattern and the others below),
    // as the whole head of a declaration. The nodes are the same, but fields
    // tell the names it declares from the fields it reads, at any depth, as
    // editors show them as declarations and not as parameters. Preferred to
    // the same text read as an expression.
    _pattern_head: $ => prec.dynamic(1, choice(
      alias($._head_block_pattern, $.block_pattern),
      alias($._head_list_pattern, $.list_pattern),
      alias($._head_cons_pattern, $.cons_pattern),
    )),

    _head_part: $ => choice(
      field('declares', $._name),
      alias($._head_block_pattern, $.block_pattern),
      alias($._head_list_pattern, $.list_pattern),
      alias($._head_cons_pattern, $.cons_pattern),
    ),

    _head_block_pattern: $ => seq(
      '{',
      repeat(seq(
        choice(
          alias($._head_pattern_field, $.block_pattern_field),
          field('declares', $._name),
        ),
        optional(','),
      )),
      '}',
    ),

    _head_pattern_field: $ => seq(
      field('reads', $._name),
      ':',
      $._head_part,
    ),

    _head_list_pattern: $ => seq(
      '[',
      $._head_part,
      repeat(seq(',', $._head_part)),
      optional(','),
      ']',
    ),

    _head_cons_pattern: $ => seq(
      '[',
      $._head_part,
      repeat(seq(',', $._head_part)),
      ':',
      field('declares', $._name),
      ']',
    ),

    // A bracket-pair head holding one block: Rowan reads it as a monadic
    // bracket pair (BracketBlockDef), and the desugarer rejects a non-empty
    // block (eu-hvuqc). Any other content that is not a parameter (see
    // _bracket_head) is rejected, as Rowan rejects it: ⟦ a b ⟧: is a
    // malformed head, and ⟦ 1 ⟧: an invalid bracket parameter pattern. The
    // block keeps the bracket_expr shape an expression has,
    // (bracket_expr (soup (block))).
    _bracket_block_head: $ => seq(
      $.bracket_open,
      alias($._bracket_block_soup, $.soup),
      $.bracket_close,
    ),

    _bracket_block_soup: $ => $.block,

    // The head of a bracket-pair declaration, as the Rowan parser reads it
    // (classify_bracket_direct in src/syntax/rowan/ast.rs): one parameter,
    // which is a plain or quoted name (⟦ x ⟧:, ⟦ 'q' ⟧:) or a list or cons
    // pattern whose elements are any patterns, so ⟦ [{m}] ⟧:, ⟦ [{k: kk, m}] ⟧: and
    // ⌈ [f: lists] ⌉: destructure the operand (eu-jd7l4). A bracket pair's
    // operand is always a list, so a block pattern directly in the head is
    // not a parameter: a non-empty block there is an error, and an empty
    // one, ⟦{}⟧:, is the monad marker (eu-hvuqc). Aliased to bracket_expr,
    // so editors keep one node type for bracket delimiters; the dynamic
    // precedence prefers it to the bracket_expr reading of the same head,
    // as ⟦ x ⟧ and ⟦ [a, b] ⟧ are also expressions.
    _bracket_head: $ => prec.dynamic(1, seq(
      $.bracket_open,
      $._bracket_param,
      $.bracket_close,
    )),

    _bracket_param: $ => choice(
      $.identifier,
      $.quoted_identifier,
      $.list_pattern,
      $.cons_pattern,
    ),

    // Block destructuring parameter in juxtaposed position: f{x y} or f{x, y}
    // Uses token.immediate to require no whitespace (matching Rust parser).
    // Fields are the same as block_pattern's: a bare identifier is a
    // shorthand binding, and `name: param` renames or destructures further,
    // recursively (f{x: px}:, f{k: {z}}:, f{k: [a, b]}: — eu-ioz21.13).
    block_param: $ => seq(
      token.immediate('{'),
      repeat(seq(
        choice($.block_pattern_field, $._name),
        optional(','),
      )),
      '}',
    ),

    // List or cons destructuring parameter in juxtaposed position: f[x, y] or f[h : t]
    // Uses token.immediate to require no whitespace.
    list_param: $ => seq(
      token.immediate('['),
      choice(
        // Cons pattern: [h : t], [h1, h2 : t]; heads may be nested patterns
        seq(
          $._param,
          repeat(seq(',', $._param)),
          ':',
          $._name,
        ),
        // List pattern: [x, y, ...]; elements may be nested patterns,
        // e.g. `live?[_, [bit, _]]` (eu-ioz21.12)
        seq(
          $._param,
          repeat(seq(',', $._param)),
          optional(','),
        ),
      ),
      ']',
    ),

    // Operator declaration patterns
    operator_declaration: $ => seq(
      '(',
      choice(
        // Idiot bracket operator: (⟦ x ⟧), (⟦ [{m}] ⟧) — declares a
        // bracket-pair function, with the same parameter as an unparenthesised
        // bracket head (_bracket_head); (⟦{}⟧) declares a monadic one
        seq($.bracket_open, $._bracket_param, $.bracket_close),
        seq($.bracket_open, '{', '}', $.bracket_close),
        // Binary operator: (l op r); an operand may be quoted, ('l' op 'r')
        seq($._name, $.operator, $._name),
        // Unary prefix operator: (op x)
        seq($.operator, $._name),
        // Unary postfix operator: (x op)
        seq($._name, $.operator),
        // Nullary operator: (op)
        $.operator,
      ),
      ')',
    ),

    // A name bound by a parameter pattern: Rowan accepts a quoted name
    // wherever it accepts a plain one (f('q'):, f({'x'}):, f([h : 't']):,
    // ('l' + 'r'):, eu-aejhk). Hidden, so trees keep the identifier and
    // quoted_identifier nodes the queries capture.
    _name: $ => choice($.identifier, $.quoted_identifier),

    // A parameter in a function declaration may be:
    //   - a plain or quoted name: f(x, y), f('q') (eu-aejhk)
    //   - a block destructuring pattern: f({x y}) or f({x: a  y: b})
    //   - a fixed-length list destructuring pattern: f([a, b])
    //   - a head/tail cons pattern: f([h : t])
    _param: $ => choice(
      $._name,
      $.block_pattern,
      $.list_pattern,
      $.cons_pattern,
    ),

    // Uses token.immediate: `f(x)` is a function declaration head, but
    // `f (x)` (with a space) is NOT — the Rowan parser only recognises a
    // parameter list immediately adjacent to the name (mirrors
    // OPEN_PAREN_APPLY vs OPEN_PAREN in src/syntax/rowan/lex.rs). Without
    // this, a bare identifier that is the *value* of one declaration can be
    // misparsed as the head of the next declaration when that next
    // declaration starts with '(' on its own line, corrupting the parse.
    parameter_list: $ => seq(
      token.immediate('('),
      optional(seq(
        $._param,
        repeat(seq(',', $._param)),
        optional(','),
      )),
      ')',
    ),

    // Block destructuring pattern in parameter position: {x y} or {x: a  y: b}
    // A block_pattern has the same surface syntax as a block but only appears
    // as a function parameter.  Fields may be shorthand (`x` binds field x),
    // renamed (`x: a` binds field x as local variable a), or nested (`x: [a,
    // b]` / `x: {y}` binds field x by destructuring it further — audit
    // report §2.6, e.g. lib/prelude.eu's `{data: [a, b]}`-shaped params and
    // tests/harness/141_deep_destructuring.eu's `{outer: {inner}}`).
    block_pattern: $ => seq(
      '{',
      repeat(seq(
        choice($.block_pattern_field, $._name),  // bare name = shorthand binding
        optional(','),
      )),
      '}',
    ),

    // A renamed/nested block_pattern field: `name: param`, where `param` is
    // recursively any pattern (identifier, nested block/list/cons pattern),
    // not the generic declaration-value soup grammar — `{outer: {inner}}`'s
    // `{inner}` is only valid as a block_pattern (bare-identifier shorthand
    // binding), not as a general block expression.
    block_pattern_field: $ => seq(
      choice($.identifier, $.quoted_identifier),
      ':',
      $._param,
    ),

    // Fixed-length list destructuring pattern: [a, b, c], with each element
    // recursively any pattern — nested lists/cons/blocks (audit report
    // §2.6, e.g. `[a, [b, c]]`, `[a, [b: c]]`, `[{x y}, z]`).
    list_pattern: $ => seq(
      '[',
      seq(
        $._param,
        repeat(seq(',', $._param)),
        optional(','),
      ),
      ']',
    ),

    // Head/tail cons destructuring pattern: [h : t] or, with multiple
    // heads, [h1, h2 : t] (audit report §2.6's "multi-head cons pattern",
    // e.g. `[a, b : rest]`). Each head is recursively any pattern (e.g.
    // `[[a, b] : rest]`'s nested-list head); the tail is always a plain
    // binding name, plain or quoted.
    // Uses ':' as the separator (not ',') to distinguish from list_pattern.
    cons_pattern: $ => seq(
      '[',
      $._param,
      repeat(seq(',', $._param)),
      ':',
      $._name,
      ']',
    ),

    // === Expressions (soup) ===

    // Soup: sequence of elements with operators between them
    // Terminates when external scanner detects a new declaration
    soup: $ => seq(
      repeat1(choice(
        $._element,
        $.operator,
      )),
    ),

    _element: $ => choice(
      $.literal,
      $.name,
      $.block,
      $.list,
      $.paren_expr,
      $.application,
      $.block_application,
      $.list_application,
      $.bracket_expr,
    ),

    // Parenthesized expression
    paren_expr: $ => seq('(', optional($.soup), ')'),

    // Function application: name(args) or element(args)
    // Callable targets mirror the Rowan parser's is_callable_terminal():
    // names, parenthesised expressions, blocks, and bracket expressions.
    application: $ => prec(2, seq(
      choice($.name, $.paren_expr, $.block, $.bracket_expr, $.application, $.block_application, $.list_application),
      $.argument_list,
    )),

    argument_list: $ => prec(2, seq(
      token.immediate('('),
      optional(seq(
        $.soup,
        repeat(seq(',', $.soup)),
        optional(','),
      )),
      ')',
    )),

    // Juxtaposed block call: f{x: 1, y: 2} — sugar for f({x: 1, y: 2}).
    // The Rust parser handles this via OPEN_BRACE_APPLY token ('{' immediately
    // following a name/expression, with no whitespace).
    // Callable targets mirror the Rowan parser's is_callable_terminal():
    // names, parenthesised expressions, and bracket expressions.
    block_application: $ => prec(2, seq(
      choice($.name, $.paren_expr, $.bracket_expr, $.application, $.block_application, $.list_application),
      $.block_argument,
    )),

    block_argument: $ => prec(2, seq(
      token.immediate('{'),
      repeat(seq(
        $.declaration,
        optional(','),
      )),
      '}',
    )),

    // Juxtaposed list call: f[1, 2] — sugar for f([1, 2]).
    // The Rust parser handles this via OPEN_SQUARE_APPLY token ('[' immediately
    // following a name/expression, with no whitespace).
    // Callable targets mirror the Rowan parser's is_callable_terminal():
    // names, parenthesised expressions, and bracket expressions.
    list_application: $ => prec(2, seq(
      choice($.name, $.paren_expr, $.bracket_expr, $.application, $.block_application, $.list_application),
      $.list_argument,
    )),

    list_argument: $ => prec(2, seq(
      token.immediate('['),
      optional(seq(
        $.soup,
        repeat(seq(',', $.soup)),
        optional(','),
      )),
      ']',
    )),

    // The delimiters of a bracket pair, named so that queries can capture
    // them alone (eu-ioz21.8).
    bracket_open: $ => BRACKET_OPEN_RE,
    bracket_close: $ => BRACKET_CLOSE_RE,

    // Idiot bracket expression: ⟦ expr ⟧, «expr», ⌈ expr ⌉, etc.
    // The bracket pair determines which bracket-pair function is applied.
    //
    // Monadic blocks use bracket syntax and may contain declarations rather
    // than plain expressions, so we allow either soup or declarations inside.
    bracket_expr: $ => seq(
      $.bracket_open,
      optional(choice(
        $.soup,
        repeat1(seq($.declaration, optional(','))),
      )),
      $.bracket_close,
    ),

    // === Literals ===

    literal: $ => choice(
      $.number,
      $.string,
      $.c_string,
      $.r_string,
      $.t_string,
      $.s_string,
      $.symbol,
    ),

    number: $ => token(choice(
      // Integer
      /-?[0-9]+/,
      // Float
      /-?[0-9]+\.[0-9]+/,
    )),

    // String with optional interpolation (plain string - no backslash escape processing)
    string: $ => seq(
      '"',
      repeat(choice(
        $.string_content,
        $.interpolation,
        $.brace_escape,
        $._lone_close_brace,
      )),
      '"',
    ),

    // C-string with C-style escape sequences
    c_string: $ => seq(
      'c"',
      repeat(choice(
        $.c_string_content,
        $.interpolation,
        $.c_escape_sequence,
        $._c_lone_close_brace,
      )),
      '"',
    ),

    // Raw string (explicit raw - same as plain, no backslash escape processing)
    r_string: $ => seq(
      'r"',
      repeat(choice(
        $.r_string_content,
        $.interpolation,
        $.brace_escape,
        $._r_lone_close_brace,
      )),
      '"',
    ),

    // T-string: ZDT (zoned date-time) literal — no interpolation, no escape processing.
    // Examples: t"2024-03-15", t"2024-03-15T14:30:00Z", t"2024-03-15T14:30:00+05:00"
    // The entire token is opaque — just a prefix + quoted date/time string.
    t_string: $ => seq(
      't"',
      optional($.t_string_content),
      '"',
    ),

    t_string_content: $ => token.immediate(prec(1, /[^"]+/)),

    // S-string: a type-data literal, s"{x: number}" — opaque, like a
    // t-string: the Rowan lexer reads the whole literal as one S_STRING
    // token, with no interpolation and no escapes (eu-ioz21.7).
    s_string: $ => seq(
      's"',
      optional($.s_string_content),
      '"',
    ),

    s_string_content: $ => token.immediate(prec(1, /[^"]+/)),

    // String content rules use token.immediate() to prevent extras
    // (especially comments starting with #) from being injected inside
    // string literals.
    string_content: $ => token.immediate(prec(1, /[^"{}]+/)),

    c_string_content: $ => token.immediate(prec(1, /[^"{}\\]+/)),

    r_string_content: $ => token.immediate(prec(1, /[^"{}]+/)),

    interpolation: $ => seq(
      '{',
      optional(field('content', $.interpolation_content)),
      optional($.format_spec),
      '}',
    ),

    // Interpolation content, as the Rowan parser reads it: one target
    // ({name}, {0}) or anaphor ({_}, {•0}), or a dotted path starting with
    // either ({foo.bar.baz}, {_.x}). A target is a run of characters up to
    // whitespace, '.', ':' or '}', as the Rowan string lexer has it.
    // Anything else in
    // the braces — a second target ({ a b }), a leading or trailing dot
    // ({.x}, {x.}) — is an error there and so an ERROR node here. The
    // type-DSL strings that nest braces ({..r}, { users: [...] }) are
    // s"..." literals (s_string), which are not interpolated.
    interpolation_content: $ => seq(
      choice(alias($._interpolation_anaphor, $.anaphor), $.interpolation_target),
      repeat(seq('.', $.interpolation_target)),
    ),

    // A format spec is ':' followed by everything up to the interpolation's
    // closing '}', as in the Rowan string lexer: {x:%5d}, {x: number}. The
    // text after the colon is one immediate token, and the dynamic
    // precedence that picked it over a soup reading of `{x:badfmt}` (when
    // interpolation content was a general soup, eu-ioz21.7) is kept as a
    // guard. The type-DSL strings that nest braces in this position are
    // s"..." literals (s_string), which are not interpolated.
    format_spec: $ => prec.dynamic(1, seq(
      ':',
      // Trailing whitespace before the '}' is not part of the spec, as in
      // the Rowan lexer ("{ s : up }" applies `up`).
      optional(alias(token.immediate(prec(2, /[^}"]*[^}"\s]/)), $.format_spec_content)),
    )),

    // A lone '}' in a plain or raw string is literal text, as in the Rowan
    // string lexer: "a}b", and "{x}}" (the interpolation's '}' then a
    // literal '}'). The lexer takes the longest match, so '}}' is still the
    // escape.
    _lone_close_brace: $ => alias('}', $.string_content),
    _r_lone_close_brace: $ => alias('}', $.r_string_content),
    // In a c-string every unescaped '}' outside an interpolation is literal
    // text ('}}' is not an escape there), as in the Rowan c-string lexer:
    // c"\{lit}" is "{lit}" (eu-oaz72.114).
    _c_lone_close_brace: $ => alias('}', $.c_string_content),

    // Brace escapes for plain and raw strings ({{ and }})
    brace_escape: $ => choice(
      '{{',
      '}}',
    ),

    // C-string escape sequences (full C-style escapes)
    c_escape_sequence: $ => choice(
      // Basic escapes: \n \r \t \\ \" \0 \{ \}
      /\\[nrt0\\"{}]/,
      // Hex escape: \xHH
      /\\x[0-9a-fA-F]{2}/,
      // Unicode 4-digit: \uHHHH
      /\\u[0-9a-fA-F]{4}/,
      // Unicode 8-digit: \UHHHHHHHH
      /\\U[0-9a-fA-F]{8}/,
    ),

    // Symbol: :name or :'quoted'. The name follows the colon immediately,
    // as in the Rowan lexer, where ':' followed by a name start or a quote
    // is a SYMBOL token and any other ':' a COLON. With whitespace allowed
    // after the colon, `x :y` would be a symbol (eu-ioz21.7). The children
    // keep the identifier / quoted_identifier node types the highlight
    // queries match on.
    symbol: $ => seq(
      ':',
      choice(
        alias(token.immediate(IDENTIFIER_RE), $.identifier),
        alias($._immediate_quoted_identifier, $.quoted_identifier),
      ),
    ),

    _immediate_quoted_identifier: $ => seq(
      token.immediate("'"),
      /[^']+/,
      "'",
    ),

    // === Names and Identifiers ===

    // Name in expression context: identifier or quoted
    // (operators are separate in expressions)
    name: $ => choice(
      $.identifier,
      $.quoted_identifier,
    ),

    // Identifiers support Unicode letters including Latin Extended, Greek,
    // Cyrillic, and Letterlike Symbols (ℕ, ℝ, ℤ etc. — used as identifiers
    // in lib/prelude.eu itself, e.g. `ℕ: iota(0)`, and in examples/aoc25/;
    // audit report §2.9, a companion gap to eu-fbyk). The Latin Extended
    // letters exclude × (U+00D7) and ÷ (U+00F7), which are operator
    // characters.
    identifier: $ => IDENTIFIER_RE,

    quoted_identifier: $ => seq(
      "'",
      /[^']+/,
      "'",
    ),

    // Operators: sequences of operator characters.
    // Bracket characters (⟦⟧⟨⟩⟪⟫⌈⌉⌊⌋) are deliberately excluded here;
    // they are the bracket_open and bracket_close tokens below.
    // ‖ (U+2016 DOUBLE VERTICAL LINE) is included as the cons operator.
    // The characters are the generated classes OPERATOR_START and
    // OPERATOR_CONT above, which a test keeps in step with the parser's lexer.
    operator: $ => token(prec(-1, OPERATOR_RE)),

    // Anaphora: _ or _0, _1, etc., or • or •0, •1, etc.
    // NOTE: bare _ and • also match the identifier regex.  Because tree-sitter's
    // lexer cannot use context to disambiguate, anaphors that overlap with
    // identifiers (_, _0, •, •0) will be lexed as identifiers.  Downstream
    // consumers (e.g. the emacs mode) can treat standalone _ / • identifiers as
    // anaphors for highlighting purposes.  Inside string
    // interpolation an anaphor is _interpolation_anaphor, aliased to anaphor.
    anaphor: $ => choice(
      /\u2022[0-9]*/,  // • followed by optional digits
      /_[0-9]*/,       // _ followed by optional digits
    ),

    // An anaphor and a target in an interpolation (see
    // interpolation_content). The target is defined after the anaphor on
    // purpose: the two have the same lexical precedence, so the longer
    // match wins (`{_private}`, `{•x}` and `{_0a}` are targets) and, for a
    // match of the same length, the rule defined first (`{_}` and `{_0}`
    // are anaphors). The anaphor is one token, not `anaphor`'s choice of
    // two, so error recovery cannot read a stray `{.x}` as a zero-width one.
    _interpolation_anaphor: $ => token(/(_|\u2022)[0-9]*/),
    interpolation_target: $ => token(/[^\s}:."]+/),

    // === Compound structures ===

    // Block: { optional-metadata declarations }
    block: $ => seq(
      '{',
      optional($.block_metadata),
      repeat(seq(
        $.declaration,
        optional(','),
      )),
      '}',
    ),

    // Block metadata: a value at the start of a block before any declarations.
    // Strings are aliased to docstring for highlighting.
    // $.literal is not used directly (it includes strings, causing conflicts);
    // instead number is listed explicitly.
    // Identifiers are excluded (ambiguous with declaration heads).
    block_metadata: $ => choice(
      alias($.string, $.docstring),
      alias($.c_string, $.docstring),
      alias($.r_string, $.docstring),
      $.symbol,
      $.block,
      $.list,
      $.number,
    ),

    // List: [elements]
    list: $ => seq(
      '[',
      optional(seq(
        $.soup,
        repeat(seq(',', $.soup)),
        optional(','),
      )),
      ']',
    ),
  },
});
