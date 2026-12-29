{*
 *  URUWorks Subtitle API
 *
 *  The contents of this file are used with permission, subject to
 *  the Mozilla Public License Version 2.0 (the "License"); you may
 *  not use this file except in compliance with the License.
 *  You may obtain a copy of the License at
 *  http://www.mozilla.org/MPL/2.0.html
 *
 *  Software distributed under the License is distributed on an
 *  "AS IS" basis, WITHOUT WARRANTY OF ANY KIND, either express or
 *  implied. See the License for the specific language governing
 *  rights and limitations under the License.
 *
 *  Copyright (C) 2001-2026 URUWorks, uruworks@gmail.com.
 *}

unit PAC;

// -----------------------------------------------------------------------------
// PAC, Screen Electronics (WinCAPS, Poliscript), binary
//
// Header: $01, 19 zeros. Then each subtitle:
//   $00, number (2 bytes LE), $60,
//   in and out time code: hhmm and ssff as decimal numbers, 2 bytes LE each,
//   length (2 bytes LE: what follows up to the end of the text),
//   vertical position (0-11: <5 top, <9 middle, else bottom),
//   $FE, alignment (0 right, 1 left, 2 center), $03, text.
// Each line break of the text is $FE, alignment, $03. '<' and '>' start and
// end italics. The letters with accents are two bytes (accent + letter, see
// PACLatinCodes); a part in UTF-8 goes between $1F $EF $BB $BF and $2E.
// Footer: $FF, 11 zeros, $11, $00 and "dummy end of file".
//
// Only the Latin code page (western languages) is read and written. A letter
// of another script is written in UTF-8, between the unicode marks.
// -----------------------------------------------------------------------------

{$mode ObjFPC}{$H+}

interface

uses
  Classes, SysUtils, UWSubtitleAPI, UWSubtitleAPI.Formats;

type

  { TUWPAC }

  TUWPAC = class(TUWSubtitleCustomFormat)
  public
    function Name: String; override;
    function Format: TUWSubtitleFormats; override;
    function Extension: String; override;
    function IsTimeBased: Boolean; override;
    function IsTextBased: Boolean; override;
    function HasStyleSupport: Boolean; override;
    function IsMine(const SubtitleFile: TUWStringList; const Row: Integer): Boolean; override;
    function LoadSubtitle(const SubtitleFile: TUWStringList; const FPS: Double; var Subtitles: TUWSubtitles): Boolean; override;
    function SaveSubtitle(const FileName: String; const FPS: Double; const Encoding: TEncoding; const Subtitles: TUWSubtitles; const SubtitleMode: TSubtitleMode; const FromItem: Integer = -1; const ToItem: Integer = -1): Boolean; override;
  end;

// for the tests: the bytes of a text and back
function PACEncodeText(const AText: String; const AAlign: Byte): TBytes;
function PACDecodeText(const ABytes: TBytes; const AFrom, ATo: Integer): String;

// -----------------------------------------------------------------------------

implementation

uses
  LazUTF8, UWSubtitleAPI.Tags, UWSystem.SysUtils, UWSystem.StrUtils,
  UWSystem.TimeUtils;

type

  TPACCode = record
    Code     : Word;   // one byte (< $100) or two
    Ch       : String;
    Priority : Byte;   // when a letter has several codes, the highest is written
  end;

const

  PACUnicodeStart : array[0..3] of Byte = ($1F, $EF, $BB, $BF);
  PACUnicodeEnd   = $2E; // '.' inside the UTF-8 part is $FF

  // Latin code page of Screen
  PACLatinCodes: array[0..339] of TPACCode = (
    (Code: $E041; Ch: 'Ã'; Priority: 2),
    (Code: $E04E; Ch: 'Ñ'; Priority: 2),
    (Code: $E04F; Ch: 'Õ'; Priority: 2),
    (Code: $E061; Ch: 'ã'; Priority: 2),
    (Code: $E06E; Ch: 'ñ'; Priority: 2),
    (Code: $E06F; Ch: 'õ'; Priority: 2),
    (Code: $E161; Ch: 'å'; Priority: 2),
    (Code: $E141; Ch: 'Å'; Priority: 2),
    (Code: $618A; Ch: 'ā'; Priority: 2),
    (Code: $418A; Ch: 'Ā'; Priority: 2),
    (Code: $458A; Ch: 'Ē'; Priority: 2),
    (Code: $658A; Ch: 'ē'; Priority: 2),
    (Code: $498A; Ch: 'Ī'; Priority: 2),
    (Code: $698A; Ch: 'ī'; Priority: 2),
    (Code: $4F8A; Ch: 'Ō'; Priority: 2),
    (Code: $6F8A; Ch: 'ō'; Priority: 2),
    (Code: $558A; Ch: 'Ū'; Priority: 2),
    (Code: $758A; Ch: 'ū'; Priority: 2),
    (Code: $0020; Ch: ' '; Priority: 2),
    (Code: $0009; Ch: ' '; Priority: 2),
    (Code: $0023; Ch: '£'; Priority: 2),
    (Code: $007C; Ch: 'æ'; Priority: 2),
    (Code: $007D; Ch: 'ø'; Priority: 2),
    (Code: $007E; Ch: '§'; Priority: 2),
    (Code: $0080; Ch: '#'; Priority: 2),
    (Code: $005C; Ch: 'Æ'; Priority: 2),
    (Code: $005D; Ch: 'Ø'; Priority: 2),
    (Code: $005E; Ch: '÷'; Priority: 2),
    (Code: $002D; Ch: '-'; Priority: 2),
    (Code: $005F; Ch: '–'; Priority: 2),
    (Code: $E54F; Ch: 'Ö'; Priority: 2),
    (Code: $E56F; Ch: 'ö'; Priority: 2),
    (Code: $E541; Ch: 'Ä'; Priority: 2),
    (Code: $E561; Ch: 'ä'; Priority: 2),
    (Code: $E555; Ch: 'Ü'; Priority: 2),
    (Code: $E575; Ch: 'ü'; Priority: 2),
    (Code: $0081; Ch: 'ß'; Priority: 2),
    (Code: $0082; Ch: '²'; Priority: 2),
    (Code: $E241; Ch: 'Á'; Priority: 2),
    (Code: $E249; Ch: 'Í'; Priority: 2),
    (Code: $E255; Ch: 'Ú'; Priority: 2),
    (Code: $E259; Ch: 'Ý'; Priority: 2),
    (Code: $E261; Ch: 'á'; Priority: 2),
    (Code: $E265; Ch: 'é'; Priority: 2),
    (Code: $E269; Ch: 'í'; Priority: 2),
    (Code: $E245; Ch: 'É'; Priority: 2),
    (Code: $E275; Ch: 'ú'; Priority: 2),
    (Code: $E279; Ch: 'ý'; Priority: 2),
    (Code: $E361; Ch: 'à'; Priority: 2),
    (Code: $E365; Ch: 'è'; Priority: 2),
    (Code: $E36F; Ch: 'ò'; Priority: 2),
    (Code: $E345; Ch: 'È'; Priority: 2),
    (Code: $E349; Ch: 'Ì'; Priority: 2),
    (Code: $E34F; Ch: 'Ò'; Priority: 2),
    (Code: $E369; Ch: 'ì'; Priority: 2),
    (Code: $E443; Ch: 'Ĉ'; Priority: 2),
    (Code: $E447; Ch: 'Ĝ'; Priority: 2),
    (Code: $E448; Ch: 'Ĥ'; Priority: 2),
    (Code: $E44A; Ch: 'Ĵ'; Priority: 2),
    (Code: $E453; Ch: 'Ŝ'; Priority: 2),
    (Code: $EA55; Ch: 'Ǔ'; Priority: 2),
    (Code: $E463; Ch: 'ĉ'; Priority: 2),
    (Code: $E467; Ch: 'ĝ'; Priority: 2),
    (Code: $E468; Ch: 'ĥ'; Priority: 2),
    (Code: $E46A; Ch: 'ĵ'; Priority: 2),
    (Code: $E473; Ch: 'ŝ'; Priority: 2),
    (Code: $EA75; Ch: 'ǔ'; Priority: 2),
    (Code: $E341; Ch: 'À'; Priority: 2),
    (Code: $E441; Ch: 'Â'; Priority: 2),
    (Code: $E461; Ch: 'â'; Priority: 2),
    (Code: $E643; Ch: 'Ç'; Priority: 2),
    (Code: $E663; Ch: 'ç'; Priority: 2),
    (Code: $E445; Ch: 'Ê'; Priority: 2),
    (Code: $E465; Ch: 'ê'; Priority: 2),
    (Code: $E545; Ch: 'Ë'; Priority: 2),
    (Code: $E565; Ch: 'ë'; Priority: 2),
    (Code: $E449; Ch: 'Î'; Priority: 2),
    (Code: $E469; Ch: 'î'; Priority: 2),
    (Code: $E549; Ch: 'Ï'; Priority: 2),
    (Code: $E569; Ch: 'ï'; Priority: 2),
    (Code: $E44F; Ch: 'Ô'; Priority: 2),
    (Code: $E46F; Ch: 'ô'; Priority: 2),
    (Code: $E355; Ch: 'Ù'; Priority: 2),
    (Code: $E375; Ch: 'ù'; Priority: 2),
    (Code: $E455; Ch: 'Û'; Priority: 2),
    (Code: $E475; Ch: 'û'; Priority: 2),
    (Code: $E559; Ch: 'Ÿ'; Priority: 2),
    (Code: $E579; Ch: 'ÿ'; Priority: 2),
    (Code: $EB41; Ch: 'Ą'; Priority: 2),
    (Code: $EB61; Ch: 'ą'; Priority: 2),
    (Code: $E243; Ch: 'Ć'; Priority: 2),
    (Code: $E263; Ch: 'ć'; Priority: 2),
    (Code: $EB45; Ch: 'Ę'; Priority: 2),
    (Code: $EB65; Ch: 'ę'; Priority: 2),
    (Code: $009C; Ch: 'Ł'; Priority: 2),
    (Code: $00BC; Ch: 'ł'; Priority: 2),
    (Code: $E24E; Ch: 'Ń'; Priority: 2),
    (Code: $E26E; Ch: 'ń'; Priority: 2),
    (Code: $E24F; Ch: 'Ó'; Priority: 2),
    (Code: $E26F; Ch: 'ó'; Priority: 2),
    (Code: $E253; Ch: 'Ś'; Priority: 2),
    (Code: $E273; Ch: 'ś'; Priority: 2),
    (Code: $E25A; Ch: 'Ź'; Priority: 2),
    (Code: $E27A; Ch: 'ź'; Priority: 2),
    (Code: $E85A; Ch: 'Ż'; Priority: 2),
    (Code: $E87A; Ch: 'ż'; Priority: 2),
    (Code: $0087; Ch: 'þ'; Priority: 2),
    (Code: $0089; Ch: 'ð'; Priority: 2),
    (Code: $0088; Ch: 'Þ'; Priority: 2),
    (Code: $008C; Ch: 'Đ'; Priority: 2),
    (Code: $E653; Ch: 'Ş'; Priority: 2),
    (Code: $E673; Ch: 'ş'; Priority: 2),
    (Code: $007B; Ch: 'ı'; Priority: 2),
    (Code: $EA67; Ch: 'ǧ'; Priority: 2),
    (Code: $EA47; Ch: 'Ǧ'; Priority: 2),
    (Code: $E849; Ch: 'İ'; Priority: 2),
    (Code: $E75A; Ch: 'Ž'; Priority: 2),
    (Code: $E753; Ch: 'Š'; Priority: 2),
    (Code: $E743; Ch: 'Č'; Priority: 2),
    (Code: $E77A; Ch: 'ž'; Priority: 2),
    (Code: $E773; Ch: 'š'; Priority: 2),
    (Code: $E763; Ch: 'č'; Priority: 2),
    (Code: $00AE; Ch: 'đ'; Priority: 2),
    (Code: $00A8; Ch: '¿'; Priority: 2),
    (Code: $00AD; Ch: '¡'; Priority: 2),
    (Code: $00A6; Ch: 'ª'; Priority: 2),
    (Code: $00A7; Ch: 'º'; Priority: 2),
    (Code: $00AB; Ch: '½'; Priority: 2),
    (Code: $00BB; Ch: '»'; Priority: 2),
    (Code: $00B3; Ch: '³'; Priority: 2),
    (Code: $001C; Ch: '“'; Priority: 2),
    (Code: $001D; Ch: '”'; Priority: 2),
    (Code: $0018; Ch: '‘'; Priority: 2),
    (Code: $0019; Ch: '’'; Priority: 2),
    (Code: $0013; Ch: '–'; Priority: 2),
    (Code: $0014; Ch: '—'; Priority: 2),
    (Code: $0083; Ch: '³'; Priority: 2),
    (Code: $005B; Ch: '¤'; Priority: 2),
    (Code: $0085; Ch: 'ŧ'; Priority: 2),
    (Code: $0086; Ch: 'Ŧ'; Priority: 2),
    (Code: $008A; Ch: '«'; Priority: 2),
    (Code: $008B; Ch: '»'; Priority: 2),
    (Code: $008E; Ch: 'Ŋ'; Priority: 2),
    (Code: $008D; Ch: 'ŋ'; Priority: 2),
    (Code: $0095; Ch: 'Ħ'; Priority: 2),
    (Code: $0096; Ch: 'ħ'; Priority: 2),
    (Code: $009A; Ch: 'Œ'; Priority: 2),
    (Code: $009B; Ch: '¢'; Priority: 2),
    (Code: $009D; Ch: '¥'; Priority: 2),
    (Code: $009E; Ch: '€'; Priority: 2),
    (Code: $00A9; Ch: '°'; Priority: 2),
    (Code: $00AA; Ch: '¾'; Priority: 2),
    (Code: $00AC; Ch: '¼'; Priority: 2),
    (Code: $00B1; Ch: '±'; Priority: 2),
    (Code: $00B5; Ch: 'µ'; Priority: 2),
    (Code: $00BA; Ch: 'œ'; Priority: 2),
    (Code: $00BF; Ch: 'ǧ'; Priority: 2),
    (Code: $00D2; Ch: '®'; Priority: 2),
    (Code: $00D4; Ch: '©'; Priority: 2),
    (Code: $4CE2; Ch: 'Ľ'; Priority: 1),
    (Code: $74E2; Ch: 'ť'; Priority: 1),
    (Code: $64E2; Ch: 'ď'; Priority: 1),
    (Code: $6CE2; Ch: 'ľ'; Priority: 1),
    (Code: $E020; Ch: '˜'; Priority: 0),
    (Code: $E045; Ch: 'Ẽ'; Priority: 2),
    (Code: $E049; Ch: 'Ĩ'; Priority: 2),
    (Code: $E055; Ch: 'Ũ'; Priority: 2),
    (Code: $E056; Ch: 'Ṽ'; Priority: 2),
    (Code: $E059; Ch: 'Ỹ'; Priority: 2),
    (Code: $E065; Ch: 'ẽ'; Priority: 2),
    (Code: $E069; Ch: 'ĩ'; Priority: 2),
    (Code: $E075; Ch: 'ũ'; Priority: 2),
    (Code: $E076; Ch: 'ṽ'; Priority: 2),
    (Code: $E079; Ch: 'ỹ'; Priority: 2),
    (Code: $E120; Ch: '˚'; Priority: 0),
    (Code: $E155; Ch: 'Ů'; Priority: 2),
    (Code: $E175; Ch: 'ů'; Priority: 2),
    (Code: $E177; Ch: 'ẘ'; Priority: 2),
    (Code: $E179; Ch: 'ẙ'; Priority: 2),
    (Code: $E220; Ch: '´'; Priority: 0),
    (Code: $E247; Ch: 'Ǵ'; Priority: 2),
    (Code: $E24B; Ch: 'Ḱ'; Priority: 2),
    (Code: $E24C; Ch: 'Ĺ'; Priority: 2),
    (Code: $E24D; Ch: 'Ḿ'; Priority: 2),
    (Code: $E250; Ch: 'Ṕ'; Priority: 2),
    (Code: $E252; Ch: 'Ŕ'; Priority: 2),
    (Code: $E257; Ch: 'Ẃ'; Priority: 2),
    (Code: $E25C; Ch: 'Ǽ'; Priority: 2),
    (Code: $E25D; Ch: 'Ǿ'; Priority: 2),
    (Code: $E267; Ch: 'ǵ'; Priority: 2),
    (Code: $E26B; Ch: 'ḱ'; Priority: 2),
    (Code: $E26C; Ch: 'ĺ'; Priority: 2),
    (Code: $E26D; Ch: 'ḿ'; Priority: 2),
    (Code: $E270; Ch: 'ṕ'; Priority: 2),
    (Code: $E272; Ch: 'ŕ'; Priority: 2),
    (Code: $E277; Ch: 'ẃ'; Priority: 2),
    (Code: $E27C; Ch: 'ǽ'; Priority: 2),
    (Code: $E27D; Ch: 'ǿ'; Priority: 2),
    (Code: $E320; Ch: '`'; Priority: 0),
    (Code: $E34E; Ch: 'Ǹ'; Priority: 2),
    (Code: $E357; Ch: 'Ẁ'; Priority: 2),
    (Code: $E359; Ch: 'Ỳ'; Priority: 2),
    (Code: $E36E; Ch: 'ǹ'; Priority: 2),
    (Code: $E377; Ch: 'ẁ'; Priority: 2),
    (Code: $E379; Ch: 'ỳ'; Priority: 2),
    (Code: $E420; Ch: '^'; Priority: 0),
    (Code: $E457; Ch: 'Ŵ'; Priority: 2),
    (Code: $E459; Ch: 'Ŷ'; Priority: 2),
    (Code: $E45A; Ch: 'Ẑ'; Priority: 2),
    (Code: $E477; Ch: 'ŵ'; Priority: 2),
    (Code: $E479; Ch: 'ŷ'; Priority: 2),
    (Code: $E47A; Ch: 'ẑ'; Priority: 2),
    (Code: $E520; Ch: '¨'; Priority: 0),
    (Code: $E548; Ch: 'Ḧ'; Priority: 2),
    (Code: $E557; Ch: 'Ẅ'; Priority: 2),
    (Code: $E558; Ch: 'Ẍ'; Priority: 2),
    (Code: $E568; Ch: 'ḧ'; Priority: 2),
    (Code: $E574; Ch: 'ẗ'; Priority: 2),
    (Code: $E577; Ch: 'ẅ'; Priority: 2),
    (Code: $E578; Ch: 'ẍ'; Priority: 2),
    (Code: $E620; Ch: '¸'; Priority: 0),
    (Code: $E644; Ch: 'Ḑ'; Priority: 2),
    (Code: $E645; Ch: 'Ȩ'; Priority: 2),
    (Code: $E647; Ch: 'Ģ'; Priority: 2),
    (Code: $E648; Ch: 'Ḩ'; Priority: 2),
    (Code: $E64B; Ch: 'Ķ'; Priority: 2),
    (Code: $E64C; Ch: 'Ļ'; Priority: 2),
    (Code: $E64E; Ch: 'Ņ'; Priority: 2),
    (Code: $E652; Ch: 'Ŗ'; Priority: 2),
    (Code: $E654; Ch: 'Ţ'; Priority: 2),
    (Code: $E664; Ch: 'ḑ'; Priority: 2),
    (Code: $E665; Ch: 'ȩ'; Priority: 2),
    (Code: $E667; Ch: 'ģ'; Priority: 2),
    (Code: $E668; Ch: 'ḩ'; Priority: 2),
    (Code: $E66B; Ch: 'ķ'; Priority: 2),
    (Code: $E66C; Ch: 'ļ'; Priority: 2),
    (Code: $E66E; Ch: 'ņ'; Priority: 2),
    (Code: $E672; Ch: 'ŗ'; Priority: 2),
    (Code: $E674; Ch: 'ţ'; Priority: 2),
    (Code: $E720; Ch: 'ˇ'; Priority: 0),
    (Code: $E741; Ch: 'Ă'; Priority: 2),
    (Code: $E744; Ch: 'Ď'; Priority: 2),
    (Code: $E745; Ch: 'Ě'; Priority: 2),
    (Code: $E747; Ch: 'Ǧ'; Priority: 2),
    (Code: $E748; Ch: 'Ȟ'; Priority: 2),
    (Code: $E749; Ch: 'Ǐ'; Priority: 2),
    (Code: $E74B; Ch: 'Ǩ'; Priority: 2),
    (Code: $E74E; Ch: 'Ň'; Priority: 2),
    (Code: $E74F; Ch: 'Ǒ'; Priority: 2),
    (Code: $E752; Ch: 'Ř'; Priority: 2),
    (Code: $E754; Ch: 'Ť'; Priority: 2),
    (Code: $E755; Ch: 'Ǔ'; Priority: 2),
    (Code: $E761; Ch: 'ă'; Priority: 2),
    (Code: $E765; Ch: 'ě'; Priority: 2),
    (Code: $E768; Ch: 'ȟ'; Priority: 2),
    (Code: $E769; Ch: 'ǐ'; Priority: 2),
    (Code: $E76A; Ch: 'ǰ'; Priority: 2),
    (Code: $E76B; Ch: 'ǩ'; Priority: 2),
    (Code: $E76E; Ch: 'ň'; Priority: 2),
    (Code: $E76F; Ch: 'ǒ'; Priority: 2),
    (Code: $E772; Ch: 'ř'; Priority: 2),
    (Code: $E775; Ch: 'ǔ'; Priority: 2),
    (Code: $E820; Ch: '˙'; Priority: 0),
    (Code: $E841; Ch: 'Ȧ'; Priority: 2),
    (Code: $E842; Ch: 'Ḃ'; Priority: 2),
    (Code: $E843; Ch: 'Ċ'; Priority: 2),
    (Code: $E844; Ch: 'Ḋ'; Priority: 2),
    (Code: $E845; Ch: 'Ė'; Priority: 2),
    (Code: $E846; Ch: 'Ḟ'; Priority: 2),
    (Code: $E847; Ch: 'Ġ'; Priority: 2),
    (Code: $E848; Ch: 'Ḣ'; Priority: 2),
    (Code: $E84D; Ch: 'Ṁ'; Priority: 2),
    (Code: $E84E; Ch: 'Ṅ'; Priority: 2),
    (Code: $E84F; Ch: 'Ȯ'; Priority: 2),
    (Code: $E850; Ch: 'Ṗ'; Priority: 2),
    (Code: $E852; Ch: 'Ṙ'; Priority: 2),
    (Code: $E853; Ch: 'Ṡ'; Priority: 2),
    (Code: $E854; Ch: 'Ṫ'; Priority: 2),
    (Code: $E857; Ch: 'Ẇ'; Priority: 2),
    (Code: $E858; Ch: 'Ẋ'; Priority: 2),
    (Code: $E859; Ch: 'Ẏ'; Priority: 2),
    (Code: $E861; Ch: 'ȧ'; Priority: 2),
    (Code: $E862; Ch: 'ḃ'; Priority: 2),
    (Code: $E863; Ch: 'ċ'; Priority: 2),
    (Code: $E864; Ch: 'ḋ'; Priority: 2),
    (Code: $E865; Ch: 'ė'; Priority: 2),
    (Code: $E866; Ch: 'ḟ'; Priority: 2),
    (Code: $E867; Ch: 'ġ'; Priority: 2),
    (Code: $E868; Ch: 'ḣ'; Priority: 2),
    (Code: $E86D; Ch: 'ṁ'; Priority: 2),
    (Code: $E86E; Ch: 'ṅ'; Priority: 2),
    (Code: $E86F; Ch: 'ȯ'; Priority: 2),
    (Code: $E870; Ch: 'ṗ'; Priority: 2),
    (Code: $E872; Ch: 'ṙ'; Priority: 2),
    (Code: $E873; Ch: 'ṡ'; Priority: 2),
    (Code: $E874; Ch: 'ṫ'; Priority: 2),
    (Code: $E877; Ch: 'ẇ'; Priority: 2),
    (Code: $E878; Ch: 'ẋ'; Priority: 2),
    (Code: $E879; Ch: 'ẏ'; Priority: 2),
    (Code: $E920; Ch: '¯'; Priority: 0),
    (Code: $E941; Ch: 'Ā'; Priority: 2),
    (Code: $E945; Ch: 'Ē'; Priority: 2),
    (Code: $E947; Ch: 'Ḡ'; Priority: 2),
    (Code: $E949; Ch: 'Ī'; Priority: 2),
    (Code: $E94F; Ch: 'Ō'; Priority: 2),
    (Code: $E955; Ch: 'Ū'; Priority: 2),
    (Code: $E959; Ch: 'Ȳ'; Priority: 2),
    (Code: $E95C; Ch: 'Ǣ'; Priority: 2),
    (Code: $E961; Ch: 'ā'; Priority: 2),
    (Code: $E965; Ch: 'ē'; Priority: 2),
    (Code: $E967; Ch: 'ḡ'; Priority: 2),
    (Code: $E969; Ch: 'ī'; Priority: 2),
    (Code: $E96F; Ch: 'ō'; Priority: 2),
    (Code: $E975; Ch: 'ū'; Priority: 2),
    (Code: $E979; Ch: 'ȳ'; Priority: 2),
    (Code: $E97C; Ch: 'ǣ'; Priority: 2),
    (Code: $EA20; Ch: 'ˇ'; Priority: 0),
    (Code: $EA41; Ch: 'Ă'; Priority: 2),
    (Code: $EA45; Ch: 'Ě'; Priority: 2),
    (Code: $EA49; Ch: 'Ǐ'; Priority: 2),
    (Code: $EA4F; Ch: 'Ǒ'; Priority: 2),
    (Code: $EA61; Ch: 'ă'; Priority: 2),
    (Code: $EA65; Ch: 'ě'; Priority: 2),
    (Code: $EA69; Ch: 'ǐ'; Priority: 2),
    (Code: $EA6F; Ch: 'ǒ'; Priority: 2),
    (Code: $EB20; Ch: '˛'; Priority: 0),
    (Code: $EB49; Ch: 'Į'; Priority: 2),
    (Code: $EB4F; Ch: 'Ǫ'; Priority: 2),
    (Code: $EB55; Ch: 'Ų'; Priority: 2),
    (Code: $EB69; Ch: 'į'; Priority: 2),
    (Code: $EB6F; Ch: 'ǫ'; Priority: 2),
    (Code: $EB75; Ch: 'ų'; Priority: 2),
    (Code: $EC20; Ch: '˝'; Priority: 0),
    (Code: $EC4F; Ch: 'Ő'; Priority: 2),
    (Code: $EC55; Ch: 'Ű'; Priority: 2),
    (Code: $EC6F; Ch: 'ő'; Priority: 2),
    (Code: $EC75; Ch: 'ű'; Priority: 2),
    (Code: $1C00; Ch: ' '; Priority: 2),
    (Code: $00C0; Ch: '['; Priority: 2),
    (Code: $00C1; Ch: ']'; Priority: 2)
  );


// -----------------------------------------------------------------------------

{ Text }

// -----------------------------------------------------------------------------

function FindCode(const ACh: String; out ACode: Word): Boolean;
var
  i, Best: Integer;
begin
  Best := -1;
  for i := 0 to High(PACLatinCodes) do
    if PACLatinCodes[i].Ch = ACh then
      if (Best < 0) or (PACLatinCodes[i].Priority > PACLatinCodes[Best].Priority) then
        Best := i;
  Result := Best >= 0;
  if Result then ACode := PACLatinCodes[Best].Code;
end;

// -----------------------------------------------------------------------------

function CodeIndex(const ACode: Word): Integer;
var
  i: Integer;
begin
  Result := -1;
  for i := 0 to High(PACLatinCodes) do
    if PACLatinCodes[i].Code = ACode then Exit(i);
end;

// -----------------------------------------------------------------------------

// is the byte the code of another letter in the table? ('#' is $80, and $23
// is '£'): then the ASCII letter can't be written as it is
function ByteIsTaken(const AByte: Byte): Boolean;
var
  i: Integer;
begin
  Result := False;
  for i := 0 to High(PACLatinCodes) do
    if PACLatinCodes[i].Code = AByte then Exit(True);
end;

// -----------------------------------------------------------------------------

function PACEncodeText(const AText: String; const AAlign: Byte): TBytes;
var
  n: Integer;
  InUnicode: Boolean;

  procedure AddByte(const B: Byte);
  begin
    SetLength(Result, n + 1);
    Result[n] := B;
    Inc(n);
  end;

  procedure EndUnicode;
  begin
    if InUnicode then AddByte(PACUnicodeEnd);
    InUnicode := False;
  end;

var
  p, Len, k: Integer;
  Ch: String;
  Code: Word;
  U: Cardinal;
begin
  Result := NIL;
  n := 0;
  InUnicode := False;
  p := 1;
  while p <= Length(AText) do
  begin
    Len := UTF8CodepointSize(@AText[p]);
    if Len < 1 then Len := 1;
    Ch := Copy(AText, p, Len);
    Inc(p, Len);

    if Ch = #13 then Continue;
    if Ch = #10 then
    begin
      EndUnicode;
      AddByte($FE);
      AddByte(AAlign);
      AddByte($03);
      Continue;
    end;

    if FindCode(Ch, Code) then
    begin
      EndUnicode;
      if Code > $FF then
      begin
        AddByte(Code shr 8);
        AddByte(Code and $FF);
      end
      else
        AddByte(Code);
      Continue;
    end;

    U := UTF8CodepointToUnicode(PChar(Ch), k);
    if (U >= $20) and (U < $7F) and not ByteIsTaken(U) then
    begin
      EndUnicode;
      AddByte(U);
    end
    else if (U >= $A0) and (U <= $FF) and not ByteIsTaken(U) then
    begin
      // ISO 8859-1
      EndUnicode;
      AddByte(U);
    end
    else
    begin
      // UTF-8 part
      if not InUnicode then
      begin
        for k := 0 to High(PACUnicodeStart) do AddByte(PACUnicodeStart[k]);
        InUnicode := True;
      end;
      for k := 1 to Length(Ch) do
        if Ord(Ch[k]) = PACUnicodeEnd then
          AddByte($FF)
        else
          AddByte(Ord(Ch[k]));
    end;
  end;
  EndUnicode;
end;

// -----------------------------------------------------------------------------

function PACDecodeText(const ABytes: TBytes; const AFrom, ATo: Integer): String;
var
  i, k, Len: Integer;
  B: Byte;
  Found: Boolean;
  InUnicode: Boolean;
begin
  Result := '';
  InUnicode := False;
  i := AFrom;
  while (i <= ATo) and (i <= High(ABytes)) do
  begin
    B := ABytes[i];

    if (i + 3 <= ATo) and (B = PACUnicodeStart[0]) and (ABytes[i+1] = PACUnicodeStart[1]) and
      (ABytes[i+2] = PACUnicodeStart[2]) and (ABytes[i+3] = PACUnicodeStart[3]) then
    begin
      InUnicode := True;
      Inc(i, 4);
      Continue;
    end;

    if B = $FE then
    begin
      // line break: $FE, alignment, $03
      InUnicode := False;
      Result := Result + LineEnding;
      Inc(i, 3);
      Continue;
    end;

    if InUnicode then
    begin
      if B = PACUnicodeEnd then
        InUnicode := False
      else if B = $FF then
        Result := Result + '.'
      else
      begin
        Len := 1;
        if B >= $F0 then Len := 4
        else if B >= $E0 then Len := 3
        else if B >= $C0 then Len := 2;
        for k := 0 to Len-1 do
          if i + k <= ATo then Result := Result + Chr(ABytes[i+k]);
        Inc(i, Len);
        Continue;
      end;
      Inc(i);
      Continue;
    end;

    // two bytes first (accent + letter), then one
    // A pair that also starts the next one ('d' + $E2 + 'u': the caron after
    // the 'd' or the acute before the 'u') is read by the higher priority:
    // 'dú', not 'ďu'
    Found := False;
    if i < ATo then
    begin
      k := CodeIndex((B shl 8) or ABytes[i+1]);
      if k >= 0 then
      begin
        Len := -1;
        if i + 1 < ATo then Len := CodeIndex((ABytes[i+1] shl 8) or ABytes[i+2]);
        if (Len < 0) or (PACLatinCodes[k].Priority > PACLatinCodes[Len].Priority) then
        begin
          Result := Result + PACLatinCodes[k].Ch;
          Inc(i, 2);
          Continue;
        end;
      end;
    end;

    for k := 0 to High(PACLatinCodes) do
      if PACLatinCodes[k].Code = B then
      begin
        Result := Result + PACLatinCodes[k].Ch;
        Found := True;
        Break;
      end;

    if not Found then
    begin
      // codes of color (1-7) and others below $0E are not text
      if (B > 13) and ((B < $80) or (B >= $A0)) then
        Result := Result + UnicodeToUTF8(B);
    end;
    Inc(i);
  end;
end;

// -----------------------------------------------------------------------------

// '<' starts italics and '>' ends them; a line that opens and doesn't close
// is italic up to its end
function PACItalicsToTS(const AText: String): String;
var
  L: TStringList;
  i, k: Integer;
  S, R: String;
  Open: Boolean;
begin
  L := TStringList.Create;
  try
    L.Text := AText;
    Result := '';
    for i := 0 to L.Count-1 do
    begin
      S := L[i];
      R := '';
      Open := False;
      for k := 1 to Length(S) do
        if S[k] = '<' then
        begin
          if not Open then R := R + '{\i1}';
          Open := True;
        end
        else if S[k] = '>' then
        begin
          if Open then R := R + '{\i0}';
          Open := False;
        end
        else
          R := R + S[k];
      if Open then R := R + '{\i0}';
      if i > 0 then Result := Result + LineEnding;
      Result := Result + Trim(R);
    end;
  finally
    L.Free;
  end;
  Result := ReplaceString(Result, '{\i0}{\i1}', '');
end;

// -----------------------------------------------------------------------------

// italics of the TS tags -> '<' and '>' on each line; the other tags are
// removed (PAC has no bold, underline or color that Tero writes)
function TSToPACItalics(const AText: String): String;
var
  L: TStringList;
  i, k, j: Integer;
  S, R, Tag: String;
  Italic, LineItalic: Boolean;
begin
  Result := '';
  Italic := False;
  L := TStringList.Create;
  try
    L.Text := ReplaceString(SplitTSTags(AText, True), #13, '');
    for i := 0 to L.Count-1 do
    begin
      S := L[i];
      R := '';
      LineItalic := Italic;
      if Italic then R := '<';
      k := 1;
      while k <= Length(S) do
      begin
        if (S[k] = '{') and (k < Length(S)) and (S[k+1] = '\') then
        begin
          j := Pos('}', S, k);
          if j > 0 then
          begin
            Tag := Copy(S, k + 1, j - k - 1);
            if (Tag = '\i1') and not LineItalic then
            begin
              R := R + '<';
              LineItalic := True;
            end
            else if (Tag = '\i0') and LineItalic then
            begin
              R := R + '>';
              LineItalic := False;
            end;
            k := j + 1;
            Continue;
          end;
        end;
        // '<' and '>' of the text would be italics
        if S[k] = '<' then R := R + '('
        else if S[k] = '>' then R := R + ')'
        else R := R + S[k];
        Inc(k);
      end;
      Italic := LineItalic;
      if LineItalic then R := R + '>';
      R := ReplaceString(R, '<>', '');
      if i > 0 then Result := Result + #10;
      Result := Result + R;
    end;
  finally
    L.Free;
  end;
end;

// -----------------------------------------------------------------------------

{ TUWPAC }

// -----------------------------------------------------------------------------

function TUWPAC.Name: String;
begin
  Result := IndexToName(Integer(Format));
end;

// -----------------------------------------------------------------------------

function TUWPAC.Format: TUWSubtitleFormats;
begin
  Result := TUWSubtitleFormats.sfPAC;
end;

// -----------------------------------------------------------------------------

function TUWPAC.Extension: String;
begin
  Result := '*.pac';
end;

// -----------------------------------------------------------------------------

function TUWPAC.IsTimeBased: Boolean;
begin
  Result := False;
end;

// -----------------------------------------------------------------------------

function TUWPAC.IsTextBased: Boolean;
begin
  Result := False;
end;

// -----------------------------------------------------------------------------

function TUWPAC.HasStyleSupport: Boolean;
begin
  Result := True;
end;

// -----------------------------------------------------------------------------

function TUWPAC.IsMine(const SubtitleFile: TUWStringList; const Row: Integer): Boolean;
var
  fs: TFileStream;
  Buf: array[0..20] of Byte;
  i: Integer;
begin
  Result := False;
  if LowerCase(ExtractFileExt(SubtitleFile.FileName)) <> '.pac' then Exit;
  if not FileExists(SubtitleFile.FileName) then Exit;
  try
    fs := TFileStream.Create(SubtitleFile.FileName, fmOpenRead or fmShareDenyWrite);
    try
      if (fs.Size < 65) or (fs.Size > 1024000) then Exit;
      if fs.Read(Buf, SizeOf(Buf)) <> SizeOf(Buf) then Exit;
    finally
      fs.Free;
    end;
    if Buf[0] <> 1 then Exit;
    for i := 1 to 20 do
      if Buf[i] <> 0 then Exit;
    Result := True;
  except
    Result := False;
  end;
end;

// -----------------------------------------------------------------------------

function TUWPAC.LoadSubtitle(const SubtitleFile: TUWStringList; const FPS: Double; var Subtitles: TUWSubtitles): Boolean;
var
  fs: TFileStream;
  Buf: TBytes;
  i, k, Len, TextEnd: Integer;
  VPos, Align: Byte;
  Item: TUWSubtitleItem;

  function TimeAt(const P: Integer): Integer;
  var
    Hi, Lo: Integer;
  begin
    Hi := Buf[P] or (Buf[P+1] shl 8); // hhmm
    Lo := Buf[P+2] or (Buf[P+3] shl 8); // ssff
    Result := TimecodeLabelToMS(Hi div 100, Hi mod 100, Lo div 100, Lo mod 100, FPS);
  end;

begin
  Result := False;
  Buf := NIL;
  fs := TFileStream.Create(SubtitleFile.FileName, fmOpenRead or fmShareDenyWrite);
  try
    SetLength(Buf, fs.Size);
    if fs.Size > 0 then fs.Read(Buf[0], fs.Size);
  finally
    fs.Free;
  end;

  // each subtitle: $60 at k, times at k+1 and k+5, length at k+9, vertical
  // position at k+11 and $FE at k+12 (or k+15 with the 3 optional bytes
  // $80 $80 $80 of some writers after the position)
  i := 16;
  while i + 4 < Length(Buf) do
  begin
    if Buf[i] = $FE then
    begin
      k := -1;
      if (Buf[i-12] >= $60) and (Buf[i-12] <= $67) then
        k := i - 12
      else if (Buf[i-15] >= $60) and (Buf[i-15] <= $67) and (Buf[i-3] = $80) then
        k := i - 15;

      if k >= 0 then
      begin
        Len := Buf[k+9] or (Buf[k+10] shl 8);
        VPos := Buf[k+11];
        Align := Buf[i+1] and $03;
        TextEnd := k + 10 + Len;
        if (Len >= 4) and (Len < 1000) and (TextEnd < Length(Buf)) then
        begin
          ClearSubtitleItem(Item);
          Item.InitialTime := TimeAt(k + 1);
          Item.FinalTime   := TimeAt(k + 5);
          Item.Text := PACItalicsToTS(PACDecodeText(Buf, i + 3, TextEnd));

          if VPos < 5 then
            Item.VAlign := svaTop
          else if VPos < 9 then
            Item.VAlign := svaCenter
          else
            Item.VAlign := svaBottom;
          case Align of
            0: Item.Align := shaRight;
            1: Item.Align := shaLeft;
          end;

          if (Item.Text <> '') or (Item.FinalTime > Item.InitialTime) then
            Subtitles.Add(Item, NIL);
          i := TextEnd + 1;
          Continue;
        end;
      end;
    end;
    Inc(i);
  end;

  Result := Subtitles.Count > 0;
end;

// -----------------------------------------------------------------------------

function TUWPAC.SaveSubtitle(const FileName: String; const FPS: Double; const Encoding: TEncoding; const Subtitles: TUWSubtitles; const SubtitleMode: TSubtitleMode; const FromItem: Integer = -1; const ToItem: Integer = -1): Boolean;
var
  fs: TStream;
  i, j, Lines: Integer;
  Txt: String;
  TextBytes: TBytes;
  Align, VPos: Byte;
  Footer: String;

  procedure W(const B: Byte);
  begin
    fs.WriteByte(B);
  end;

  procedure W16(const V: Integer);
  begin
    W(V and $FF);
    W((V shr 8) and $FF);
  end;

  procedure WriteTime(const MS: Integer);
  var
    H, M, S, F: Integer;
  begin
    MSToTimecodeLabel(MS, FPS, H, M, S, F);
    if H > 99 then H := 99;
    W16(H * 100 + M);
    W16(S * 100 + F);
  end;

begin
  Result := False;
  if FileName.IsEmpty then Exit;
  fs := TFileStream.Create(FileName, fmCreate);
  try
    // header, and the start of the first subtitle (number 0)
    W(1);
    for i := 1 to 22 do W(0);
    W($60);

    for i := FromItem to ToItem do
    begin
      Txt := iff(SubtitleMode = smText, Subtitles.Text[i], Subtitles.Translation[i]);
      Txt := TSToPACItalics(Txt);
      Lines := 1;
      for j := 1 to Length(Txt) do
        if Txt[j] = #10 then Inc(Lines);

      case Subtitles[i].Align of
        shaLeft  : Align := 1;
        shaRight : Align := 0;
      else
        Align := 2;
      end;
      case Subtitles[i].VAlign of
        svaTop    : VPos := 0;
        svaCenter : VPos := 5;
      else
        // the last line on row 11
        if Lines > 11 then VPos := 0 else VPos := 12 - Lines;
      end;

      TextBytes := PACEncodeText(Txt, Align);

      WriteTime(Subtitles.InitialTime[i]);
      WriteTime(Subtitles.FinalTime[i]);
      W16(Length(TextBytes) + 4);
      W(VPos);
      W($FE);
      W(Align);
      W($03);
      if Length(TextBytes) > 0 then fs.WriteBuffer(TextBytes[0], Length(TextBytes));

      if i < ToItem then
      begin
        W(0);
        W16(i - FromItem + 1);
        W($60);
      end;
    end;

    // footer
    W($FF);
    for i := 1 to 11 do W(0);
    W($11);
    W(0);
    Footer := 'dummy end of file';
    fs.WriteBuffer(Footer[1], Length(Footer));
    Result := True;
  finally
    fs.Free;
  end;
end;

// -----------------------------------------------------------------------------

end.
