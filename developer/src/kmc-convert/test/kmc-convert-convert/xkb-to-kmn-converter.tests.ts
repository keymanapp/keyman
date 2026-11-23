/*
 * Keyman is copyright (C) SIL Global. MIT License.
 *
 * Created by S. Schmitt on 2025-05-12
 *
 * Tests for XkbToKmnConverter, XkbFileReader, KmnFileWriter
 *
 */
import 'mocha';
import { assert } from 'chai';
//import * as NodeAssert from 'node:assert';
import { compilerTestCallbacks, compilerTestOptions, makePathToFixture } from './../helpers/index.js';
import { /*ActionStateOutput, KeylayoutFileData,*/ XkbToKmnConverter } from '../../src/kmc-convert-convert/xkb-to-kmn-converter.js';
import { XkbFileReader } from '../../src/kmc-convert-read/xkb-file-reader.js';
//import { ConverterMessages } from '../../src/converter-messages.js';

describe('XkbToKmnConverter', function () {

  before(function () {
    compilerTestCallbacks.clear();
  });

  describe('Xkb-kmn: Run XKB file', function () {
    const sut = new XkbToKmnConverter(compilerTestCallbacks, compilerTestOptions);
    [
      [makePathToFixture('../data/tests-xkb-kmn/XKB_complete.xkb')],
    ].forEach(function (files) {
      it(files + " should give no errors ", async function () {
        sut.run(files[0]);
        assert.isTrue(compilerTestCallbacks.messages.length === 0);
      });
    });
  });

  describe('XKB findLevel ', function () {

    const sut = new XkbToKmnConverter(compilerTestCallbacks, compilerTestOptions);
    const testCases: [string, (string | number)[], string | null][] = [

      ['<KP01>', ['2'], 'ONE_LEVEL'],
      ['<AE01>', ['2'], 'ONE_LEVEL'],
      ['<KP01>', ['KP_5'], 'ONE_LEVEL'],
      ['<AE01>', ['KP_5'], 'ONE_LEVEL'],

      ['<AE01>', ['a', 'A'], 'ALPHABETIC'],
      ['<AE01>', ['A', 'a'], 'ALPHABETIC'],
      ['<AE01>', ['ä', 'Ä'], 'ALPHABETIC'],
      ['<AE01>', ['ß', 'ẞ'], 'ALPHABETIC'],
      ['<KP01>', ['a', 'A'], 'ALPHABETIC'],

      ['<KP01>', ['2', 'q'], 'KEYPAD'],
      ['<KP01>', ['2', 'KP_5'], 'KEYPAD'],
      ['<KP01>', ['KP_5', '2'], 'KEYPAD'],
      ['<KP01>', ['KP_5', 'KP_5'], 'KEYPAD'],
      ['<KP01>', ['A', 'A'], 'KEYPAD'],

      ['<AE01>', ['2', 'q'], 'TWO_LEVEL'],
      ['<AE01>', ['2', 'KP_5'], 'TWO_LEVEL'],
      ['<AE01>', ['KP_5', '2'], 'TWO_LEVEL'],
      ['<AE01>', ['KP_5', 'KP_5'], 'TWO_LEVEL'],
      ['<AE01>', ['A', 'A'], 'TWO_LEVEL'],

      ['<AE01>', ['A', 'a', 'b', 'c'], 'FOUR_LEVEL_ALPHABETIC'],
      ['<AE01>', ['A', 'a', 'b'], 'FOUR_LEVEL_ALPHABETIC'],
      ['<AE01>', ['A', 'a', 'KP_5', 'at'], 'FOUR_LEVEL_ALPHABETIC'],
      ['<AE01>', ['a', 'A', 'KP_5', 'at'], 'FOUR_LEVEL_ALPHABETIC'],
      ['<KP01>', ['A', 'a', 'KP_5', 'at'], 'FOUR_LEVEL_ALPHABETIC'],
      ['<KP01>', ['a', 'A', 'KP_5', 'at'], 'FOUR_LEVEL_ALPHABETIC'],
      ['<KP01>', ['ß', 'ẞ', 'ß', 'ẞ'], 'FOUR_LEVEL_ALPHABETIC'],

      ['<KP01>', ['KP_5', 'B', 'C'], 'FOUR_LEVEL_KEYPAD'],
      ['<KP01>', ['KP_5', 'KP_5', 'C', 'E'], 'FOUR_LEVEL_KEYPAD'],
      ['<KP01>', ['A', 'KP_5', 'a', 'at'], 'FOUR_LEVEL_KEYPAD'],

      ['<AE01>', ['A', 'B', 'C'], 'FOUR_LEVEL'],
      ['<AE01>', ['KP_5', 'B', 'C'], 'FOUR_LEVEL'],
      ['<AE01>', ['KP_5', 'KP_5', 'C', 'E'], 'FOUR_LEVEL'],
      ['<AE01>', ['A', 'KP_5', 'a', 'at'], 'FOUR_LEVEL'],
      ['<AE01>', ['2', 'q', 'at', 'KP_5'], 'FOUR_LEVEL'],
      ['<AE01>', ['a', 'a', 'KP_5', 'at'], 'FOUR_LEVEL'],
      ['<AE01>', ['A', 'b', 'KP_5', 'at'], 'FOUR_LEVEL'],
      ['<KP01>', ['2', 'q', 'at', '8'], 'FOUR_LEVEL'],

      ['<KP01>', ['A', 'B', 'C', 'D', 'E'], 'FIVE_LEVEL'],
      ['<AE01>', ['A', 'B', 'C', 'D', 'E'], 'FIVE_LEVEL'],
      ['<KP01>', ['KP_5', 'KP_5', 'C', 'D', 'E'], 'FIVE_LEVEL'],
      ['<AE01>', ['KP_5', 'KP_5', 'C', 'D', 'E'], 'FIVE_LEVEL'],

      ['<KP02>', ['KP_5', 'KP_5', 'KP_5', 'KP_5', 'C', 'E'], 'EIGHT_LEVEL'],
      ['<KP02>', ['A', 'a', 'KP_5', 'KP_5', 'C', 'E'], 'EIGHT_LEVEL'],
      ['<AE01>', ['KP_5', 'KP_5', 'KP_5', 'KP_5', 'C', 'E'], 'EIGHT_LEVEL'],
      ['<AE01>', ['A', 'B', 'C', 'D', 'E', 'F', 'G', 'H'], 'EIGHT_LEVEL'],
      ['<AE01>', ['A', 'B', 'C', 'D', 'E', 'F', 'G'], 'EIGHT_LEVEL'],
      ['<AE01>', ['A', 'B', 'C', 'D', 'E', 'F'], 'EIGHT_LEVEL'],
      ['<AE01>', ['A', 'a', 'C', 'D', 'E', 'F'], 'EIGHT_LEVEL'],

      ['<AE01>', [], null],
      ['<AE01>', ['A', 'B', 'C', 'D', 'E', 'F', 'G', 'H', 'I'], null],
    ];
    testCases.forEach(function (values) {
      it(("findLevel(" + values[0] + values[1]).padEnd(0, " ") + " should return " + "'" + values[2] + "'", async function () {
        const result = sut.unitTestEndpoints.findLevel(values[0], values[1].map(String));
        assert.equal(result, (values[2]));
      });
    });
  });

  describe('Xkb-kmn: convertModifier', function () {

    const sut = new XkbToKmnConverter(compilerTestCallbacks, compilerTestOptions);
    const testCases: [string, string][] =
      [
        ['+', ' '],
        ['Shift', 'SHIFT'],
        ['Shift_L', 'LSHIFT'],
        ['Shift_R', 'RSHIFT'],
        ['Control', 'CTRL'],
        ['Control_L', 'LCTRL'],
        ['Control_R', 'RCTRL'],
        ['Lock', 'CAPS'],
        ['Base', ''],
        ['LevelThree', 'RALT'],
        ['Alt_R', 'RALT'],
        ['Alt_L', 'LALT'],
        ['Lock+LevelThree', 'CAPS RALT'],
        ['Shift+Control', 'SHIFT CTRL'],
        ['Shift+LevelThree', 'SHIFT RALT'],
        ['Control_L+Alt_L', 'LCTRL LALT'],
        ['Shift_R+Control_R+Alt_R', 'RSHIFT RCTRL RALT'],
        ['Lock+Shift+LevelThree', 'CAPS SHIFT RALT'],
        ['Base+Shift', ' SHIFT'],
        ['Shift+Base', 'SHIFT '],
        ['UNKNOWN', 'UNKNOWN'],
        ['UNKNOWN+MOREUNKNOWN', 'UNKNOWN MOREUNKNOWN'],
        ['Shift+Base', 'SHIFT '],
        ['', ''],
        /* [undefined, ''],
         [null, '']*/
      ];
    testCases.forEach(function (values) {
      it(("convertModifier(" + values[0]).padEnd(0, " ") + " should return " + "'" + values[1] + "'", async function () {
        const result = sut.unitTestEndpoints.convertModifier(values[0]);
        assert.equal(result, (values[1]));
      });
    });
  });

  describe('XKB get_KMVirtKC_from_keyname ', function () {
    const sut = new XkbToKmnConverter(compilerTestCallbacks, compilerTestOptions);
    const testCases: [string | null | undefined, string][] =
      [
        ['<TLDE>', 'K_BKQUOTE'],
        ['<AE06>', 'K_6'],
        ['', null],
        ['<AE06', null],
        ['AE06>', null],
        ['AE06', null],
        ['<A1>', null],
        ['<xx>', null],
        ['<AC99>', null],
        ['<AC999999>', null],
        ['UNKNOWN', null],
        [undefined, null],
        [null, null]
      ];
    testCases.forEach(function (values) {
      it(("get_KMVirtKC_from_keyname(" + values[0]).padEnd(0, " ") + ") should return " + "'" + values[1] + "'", async function () {
        const result = sut.unitTestEndpoints.get_KMVirtKC_from_keyname(values[0]);
        assert.equal(result, (values[1]));
      });
    });
  });

  describe('Xkb-kmn: keysymNameToChar ', function () {
    const sut = new XkbToKmnConverter(compilerTestCallbacks, compilerTestOptions);
    [
      ['a', 'a'],
      ['7', '7'],
      ['U068', 'h'],
      ['U0067', 'g'],
      ['U0167', 'ŧ'],
      ['U1067', 'ၧ'],
      ['U2345', '⍅'],
      ['U1234', 'ሴ'],
      ['U1F600', '😀'],
      ['0x1001234', 'ሴ'],
      ['THORN', 'Þ'],
      ['Thorn', 'Þ'],
      ['ssharp', 'ß'],
      ['U1E9E', 'ẞ'],
      ['ẞ', 'ẞ'],
      ['apostrophe', "'"],
      ['quoteright', "'"],
      ['0x01001E9E', 'ẞ'],
      ['0x01000100', 'Ā'],
      ['0x010000FF', null],
      ['0x01110000', null],
      ['', '"" not found!'],
      ['😎', '"😎" not found!'],
      ['ሴ', '"ሴ" not found!'],
      ['U+17', '"U+17" not found!'],
      ['&#x61;', '"&#x61;" not found!'],
      ['&#61;', '"&#61;" not found!'],
      ['Ethiopic Syllable See', '"Ethiopic Syllable See" not found!'],
      ['NoSymbol', '"NoSymbol" not found!'],
      ['blabla', '"blabla" not found!'],
      [null, '"null" not found!'],
      [undefined, '"undefined" not found!'],
    ].forEach(function (values) {
      it(("get_Output_FromOutputname(" + values[0] + ")").padEnd(26, " ") + " should return " + "'" + values[1] + "'", async function () {
        const result = sut.unitTestEndpoints.keysymNameToChar(values[0] as string);
        assert.equal(result, values[1]);
      });
    });
  });

  describe('Xkb-kmn: getModifierObject', function () {

    const type_definitions =
      'type"ONE_LEVEL"{modifiers=none;level_name[Level1]="Any";};'
      + 'type"TWO_LEVEL"{modifiers=Shift;map[Shift]=Level2;level_name[Level1]="Base";level_name[Level2]="Shift";}'
      + 'type"FOUR_LEVEL"{modifiers=Shift+LevelThree;map[Shift]=Level2;map[LevelThree]=Level3;map[Shift+LevelThree]=Level4;level_name[Level1]="Base";level_name[Level2]="Shift";level_name[Level3]="AltBase";level_name[Level4]="ShiftAlt";};'
      + 'type"FOUR_LEVEL_ALPHABETIC"{modifiers=Shift+Lock+LevelThree;map[Shift]=Level2;map[Lock]=Level2;map[LevelThree]=Level3;map[Shift+LevelThree]=Level4;map[Lock+LevelThree]=Level4;map[Shift+Lock+LevelThree]=Level3;level_name[Level1]="Base";level_name[Level2]="Shift";level_name[Level3]="AltBase";level_name[Level4]="ShiftAlt";};'
      + 'type"FOUR_LEVEL_SEMIALPHABETIC"{modifiers=Shift+Lock+LevelThree;map[Shift]=Level2;map[Lock]=Level2;map[LevelThree]=Level3;map[Shift+LevelThree]=Level4;map[Lock+LevelThree]=Level3;preserve[Lock+LevelThree]=Lock;map[Shift+Lock+LevelThree]=Level4;preserve[Shift+Lock+LevelThree]=Lock;level_name[Level1]="Base";level_name[Level2]="Shift";level_name[Level3]="AltBase";level_name[Level4]="ShiftAlt";};'
      + 'type"FOUR_LEVEL_MIXED_KEYPAD"{modifiers=Shift+NumLock+LevelThree;map[NumLock]=Level2;map[Shift]=Level2;map[LevelThree]=Level3;map[NumLock+LevelThree]=Level3;map[Shift+LevelThree]=Level4;map[Shift+NumLock+LevelThree]=Level4;level_name[Level1]="Base";level_name[Level2]="Number";level_name[Level3]="AltBase";level_name[Level4]="ShiftAlt";};'
      + 'type"FOUR_LEVEL_X"{modifiers=Shift+Control+Alt+LevelThree;map[LevelThree]=Level2;map[Shift+LevelThree]=Level3;map[Control+Alt]=Level4;level_name[Level1]="Base";level_name[Level2]="AltBase";level_name[Level3]="ShiftAlt";level_name[Level4]="Ctrl+Alt";};'
      + 'type"SEPARATE_CAPS_AND_SHIFT_ALPHABETIC"{modifiers=Shift+Lock+LevelThree;map[Shift]=Level2;map[Lock]=Level4;preserve[Lock]=Lock;map[LevelThree]=Level3;map[Shift+LevelThree]=Level4;map[Lock+LevelThree]=Level3;preserve[Lock+LevelThree]=Lock;map[Shift+Lock+LevelThree]=Level3;level_name[Level1]="Base";level_name[Level2]="Shift";level_name[Level3]="AltGrBase";level_name[Level4]="ShiftAltGr";};'
      + 'type"FOUR_LEVEL_PLUS_LOCK"{modifiers=Shift+Lock+LevelThree;map[Shift]=Level2;map[LevelThree]=Level3;map[Shift+LevelThree]=Level4;map[Lock]=Level5;map[Shift+Lock]=Level2;map[Lock+LevelThree]=Level3;map[Shift+Lock+LevelThree]=Level4;level_name[Level1]="Base";level_name[Level2]="Shift";level_name[Level3]="AltBase";level_name[Level4]="ShiftAlt";level_name[Level5]="Lock";};'
      + 'type"FOUR_LEVEL_KEYPAD"{modifiers=Shift+NumLock+LevelThree;map[Shift]=Level2;map[NumLock]=Level2;map[LevelThree]=Level3;map[Shift+LevelThree]=Level4;map[NumLock+LevelThree]=Level4;map[Shift+NumLock+LevelThree]=Level3;level_name[Level1]="Base";level_name[Level2]="Number";level_name[Level3]="AltBase";level_name[Level4]="AltNumber";};};'
      + 'type"EIGHT_LEVEL"{modifiers=Shift+LevelThree+LevelFive;map[Shift]=Level2;map[LevelThree]=Level3;map[Shift+LevelThree]=Level4;map[LevelFive]=Level5;map[Shift+LevelFive]=Level6;map[LevelThree+LevelFive]=Level7;map[Shift+LevelThree+LevelFive]=Level8;level_name[Level1]="Base";level_name[Level2]="Shift";level_name[Level3]="AltBase";level_name[Level4]="ShiftAlt";level_name[Level5]="X";level_name[Level6]="XShift";level_name[Level7]="XAltBase";level_name[Level8]="XShiftAlt";};';

    const sut = new XkbToKmnConverter(compilerTestCallbacks, compilerTestOptions);
    const testCases: [string, string, string[]][] =
      [
        //Todo kmc-convert check tests after CAPS-NCAPS issue is solved
        //Todo kmc-convert this should work when LevelFive is processed properly (LevelFive should be replaced by some key)      
        [type_definitions, 'EIGHT_LEVEL', ['', 'SHIFT', 'RALT', 'SHIFT RALT', 'LevelFive', 'SHIFT LevelFive', 'RALT LevelFive', 'SHIFT RALT LevelFive']],

        [type_definitions, 'ONE_LEVEL', ['', '', '', '', '', '', '', '']],
        [type_definitions, 'TWO_LEVEL', ['', 'SHIFT', '', '', '', '', '', '']],
        [type_definitions, 'FOUR_LEVEL', ['', 'SHIFT', 'RALT', 'SHIFT RALT', '', '', '', '']],
        [type_definitions, '', null],
        [type_definitions, 'UNKNOWN', null],
        [type_definitions, undefined, null],
        [type_definitions, null, null],
        ['', 'TWO_LEVEL', null],
        [null, 'TWO_LEVEL', null],
        [undefined, 'TWO_LEVEL', null],

      ];
    testCases.forEach(function (values) {
      it(("getModifierObject( " + values[1]).padEnd(0, " ") + ") should return " + "'" + values[2] + "'", async function () {
        const result = sut.unitTestEndpoints.getModifierObject(values[0], values[1]);
        const resultarray: (string)[] | null = (result === null)
          ? null
          : [
            result.maps[0]?.modifierCombination[0] ?? '',
            result.maps[1]?.modifierCombination[0] ?? '',
            result.maps[2]?.modifierCombination[0] ?? '',
            result.maps[3]?.modifierCombination[0] ?? '',
            result.maps[4]?.modifierCombination[0] ?? '',
            result.maps[5]?.modifierCombination[0] ?? '',
            result.maps[6]?.modifierCombination[0] ?? '',
            result.maps[7]?.modifierCombination[0] ?? ''];
        console.log("resultarray ", resultarray);
        console.log("(values[2] ", values[2]);

        assert.deepEqual(resultarray, values[2]);
      });
    });

  });

  describe('Xkb-kmn: convert', function () {
    const sut = new XkbToKmnConverter(compilerTestCallbacks, compilerTestOptions);
    const sutR = new XkbFileReader(compilerTestCallbacks);

    // ProcessedData from usable file
    const inputFilename = makePathToFixture('../data/tests-xkb-kmn/XKB_complete.xkb');
    const read = sutR.read(compilerTestCallbacks.loadFile(inputFilename));
    const converted = sut.unitTestEndpoints.convert(read, inputFilename.replace(/\.xkb$/, '.kmn'));

    // ProcessedData from unavailable file
    const inputFilenameUnavailable = makePathToFixture('../data/tests-xkb-kmn/XKB_unavailable.xkb');
    const readUnavailable = sutR.read(compilerTestCallbacks.loadFile(inputFilenameUnavailable));
    const convertedUnavailable = sut.unitTestEndpoints.convert(readUnavailable, inputFilenameUnavailable.replace(/\.xkb$/, '.kmn'));

    // ProcessedData from empty file
    const inputFilenameEmpty = makePathToFixture('../data/tests-xkb-kmn/XKB_empty.xkb');
    const readEmpty = sutR.read(compilerTestCallbacks.loadFile(inputFilenameEmpty));
    const convertedEmpty = sut.unitTestEndpoints.convert(readEmpty, inputFilenameEmpty);

    it('should return converted array on correct input', async function () {
      assert.isTrue(converted.rules.length !== 0);
    });

    it('should return empty on empty name as input', async function () {
      assert.isNull(convertedUnavailable);
    });

    it('should return empty on empty input', async function () {
      assert.isNull(convertedEmpty);
    });

    it('should return empty array of rules on null input', async function () {
      const convertedRule = sut.unitTestEndpoints.convert(null, 'ABC.kmn');
      assert.isNull(convertedRule);
    });
  });
  //..................................................................


  describe('TODO Xkb-kmn: createRuleData', function () {
    it(" TODO ", async function () {
      assert.isTrue(true);
    });
  });
  describe('TODO Xkb-kmn: replaceNamesWithCharacter', function () {
    it(" TODO ", async function () {
      assert.isTrue(true);
    });
  });
  describe('TODO Xkb-kmn: completeType', function () {
    it(" TODO ", async function () {
      assert.isTrue(true);
    });
  });
  describe('TODO Xkb-kmn: collectData', function () {
    it(" TODO ", async function () {
      assert.isTrue(true);
    });
  });
  describe('TODO Xkb-kmn: getLayouts', function () {
    it(" TODO ", async function () {
      assert.isTrue(true);
    });
  });
  describe('TODO Xkb-kmn: reviewRuleInputData', function () {
    it(" TODO ", async function () {
      assert.isTrue(true);
    });
  });


  /*
    describe('Xkb-kmn: RunTestFiles resulting in errors ', function () {
      const sut = new XkbToKmnConverter(compilerTestCallbacks, compilerTestOptions);
      [
        [makePathToFixture('../data/tests-xkb-kmn/Test_DifferentAmountOfMapSelectInKeyMapERROR.keylayout')],
        [makePathToFixture('../data/tests-xkb-kmn/Test_MissingkeyERROR.keylayout')],
        [makePathToFixture('../data/tests-xkb-kmn/Test_MissingkeyMapERROR.keylayout')],
        [makePathToFixture('../data/tests-xkb-kmn/Test_MissingLayoutsERROR.keylayout')],
        [makePathToFixture('../data/tests-xkb-kmn/Test_MissingmodifierMapERROR.keylayout')],
        [makePathToFixture('../data/tests-xkb-kmn/Test_MissingkeyMapSetERROR.keylayout')],
        [makePathToFixture('../data/tests-xkb-kmn/Test_MissingActionsERROR.keylayout')],
        [makePathToFixture('../data/tests-xkb-kmn/Test_MissingTerminatorsERROR.keylayout')],
        [makePathToFixture('../data/tests-xkb-kmn/Test_MissingAllERROR.keylayout')],
      ].forEach(function (files) {
        it(files + " should give an error ", async function () {
          sut.run(files[0]);
          assert.isTrue(compilerTestCallbacks.messages.length > 0);
        });
      });
    });

    describe('Xkb-kmn: RunSpecialTestFiles - create Error: unsupported characters', function () {
      const sut = new XkbToKmnConverter(compilerTestCallbacks, compilerTestOptions);
      [
        [makePathToFixture('../data/tests-xkb-kmn/Test_characters.keylayout')],
      ].forEach(function (files) {
        it(files + " should give Error: unsupported characters ", async function () {
          sut.run(files[0]);
          assert.isTrue(compilerTestCallbacks.messages.length === 1);
        });
      });
    });

    describe('Xkb-kmn: RunSpecialTestFiles - create Error: undefined action', function () {
      const sut = new XkbToKmnConverter(compilerTestCallbacks, compilerTestOptions);
      [
        [makePathToFixture('../data/tests-xkb-kmn/Test_undefinedAction.keylayout')],
      ].forEach(function (files) {
        it(files + " should give Error: undefined action detected", async function () {
          sut.run(files[0]);
          assert.isTrue(compilerTestCallbacks.messages.length === 1);
          assert.equal(compilerTestCallbacks.messages[0].code, 5292040);
        });
      });
    });

    describe('Xkb-kmn: run() ', function () {
      const sut = new XkbToKmnConverter(compilerTestCallbacks, compilerTestOptions);

      it('run() should throw on null input file name and null output file name', async function () {
        // note, could use 'chai as promised' library to make this more fluent:
        const result = sut.run(null, null);
        assert.isNotNull(result);
        assert.equal(compilerTestCallbacks.messages.length, 1);
        assert.deepEqual(compilerTestCallbacks.messages[0], ConverterMessages.Error_FileNotFound({ inputFilename: null }));
      });

      it('run() should throw on null input file name and empty output file name', async function () {
        const result = sut.run(null, '');
        assert.isNotNull(result);
        assert.equal(compilerTestCallbacks.messages.length, 1);
        assert.deepEqual(compilerTestCallbacks.messages[0], ConverterMessages.Error_FileNotFound({ inputFilename: null }));
      });

      it('run() should throw on null input file name and unknown output file name', async function () {
        const result = sut.run(null, 'X');
        assert.isNotNull(result);
        assert.equal(compilerTestCallbacks.messages.length, 1);
        assert.deepEqual(compilerTestCallbacks.messages[0], ConverterMessages.Error_FileNotFound({ inputFilename: null }));
      });

      it('run() should throw on unavailable input file name and null output file name', async function () {
        const inputFilename = makePathToFixture('../data/tests-xkb-kmn/Unavailable.keylayout');
        const result = sut.run(inputFilename, null);
        assert.isNotNull(result);
        assert.equal(compilerTestCallbacks.messages.length, 2);
        assert.deepEqual(compilerTestCallbacks.messages[0], ConverterMessages.Error_UnableToRead());
        assert.equal(compilerTestCallbacks.messages[1].code, 5292037);
      });
    });

    describe('Xkb-kmn: Run kmc-convert with or without outputfile name', async function () {
      this.timeout(5000); // allow longer time for this test
      const sut = new XkbToKmnConverter(compilerTestCallbacks, compilerTestOptions);
      const infile = '../data/tests-xkb-kmn/Test.keylayout';
      [
        [makePathToFixture('../data/tests-xkb-kmn/Test.kmn')],
        [makePathToFixture('')],
        [],
        [null],
        [makePathToFixture('../data/tests-xkb-kmn/test_OtherOutputName.kmn')],
        [makePathToFixture('../data/tests-xkb-kmn/OutputXName.bb')],
      ].forEach(function (files) {
        it(infile + " should run ", async function () {
          await NodeAssert.doesNotReject(async () => sut.run(makePathToFixture(infile), files[0]));
          assert.equal(compilerTestCallbacks.messages.length, 0);
        });
      });
    });

    describe('Xkb-kmn: convert() ', function () {
      const sut = new XkbToKmnConverter(compilerTestCallbacks, compilerTestOptions);
      const sutR = new XkbFileReader(compilerTestCallbacks);

      // ProcessedData from usable file
      const inputFilename = makePathToFixture('../data/tests-xkb-kmn/Test.keylayout');
      const read = sutR.read(compilerTestCallbacks.loadFile(inputFilename));
      const converted = sut.convertBound.convert(read, inputFilename.replace(/\.keylayout$/, '.kmn'));

      // ProcessedData from unavailable file
      const inputFilenameUnavailable = makePathToFixture('../data/tests-xkb-kmn/X.keylayout');
      const readUnavailable = sutR.read(compilerTestCallbacks.loadFile(inputFilenameUnavailable));
      const convertedUnavailable = sut.convertBound.convert(readUnavailable, inputFilenameUnavailable.replace(/\.keylayout$/, '.kmn'));

      // ProcessedData from empty file
      const inputFilenameEmpty = makePathToFixture('');
      const readEmpty = sutR.read(compilerTestCallbacks.loadFile(inputFilenameEmpty));
      const convertedEmpty = sut.convertBound.convert(readEmpty, inputFilenameEmpty);

      it('should return converted array on correct input', async function () {
        assert.isTrue(converted.rules.length !== 0);
      });

      it('should return empty on empty name as input', async function () {
        assert.isNull(convertedUnavailable);
      });

      it('should return empty on empty input', async function () {
        assert.isNull(convertedEmpty);
      });

      it('should return empty array of rules on null input', async function () {
        const convertedRule = sut.convertBound.convert(null, 'ABC.kmn');
        assert.isNull(convertedRule);
      });
    });

    describe('Xkb-kmn: createKmnModifier ', function () {
      const sut = new XkbToKmnConverter(compilerTestCallbacks, compilerTestOptions);
      [
        [' ', true, 'NCAPS'],
        [' ', false, ''],

        ['NCAPS', true, 'NCAPS'],
        ['NCAPS', false, ''],
        ['caps', true, 'CAPS'],
        ['CAPS', true, 'CAPS'],
        ['CAPS?', true, 'NCAPS'],
        ['CAPS', false, 'CAPS'],
        ['CAPS?', false, ''],
        ['CAPS? NCAPS', true, 'NCAPS'],
        ['CAPS NCAPS', true, 'CAPS NCAPS'],
        ['caps ncaps', true, 'CAPS NCAPS'],
        ['NCAPS shift', true, 'NCAPS SHIFT'],
        ['shift', true, 'NCAPS SHIFT'],
        ['leftshift', true, 'NCAPS SHIFT'],
        ['rightShift', true, 'NCAPS SHIFT'],
        ['shift', false, 'SHIFT'],
        ['leftshift', false, 'SHIFT'],
        ['rightShift', false, 'SHIFT'],
        ['shift rightShift?', true, 'NCAPS SHIFT'],
        ['rightShift?', true, 'NCAPS'],
        ['shift Shift?', true, 'NCAPS SHIFT'],
        ['shift rightShift? caps? rightOption? rightControl', true, 'NCAPS SHIFT RCTRL'],
        ['leftshift rightShift? caps? rightOption? rightControl', true, 'NCAPS SHIFT RCTRL'],
        ['anycontrol', true, 'NCAPS CTRL'],
        ['shift?', true, 'NCAPS'],
        ['?', true, 'NCAPS'],
        ['?', false, ''],
        ['', true, 'NCAPS'],
        [' ', false, ''],
        ['wrongModifierName', false, 'wrongModifierName'],
        ['shift', false, 'SHIFT'],
        ['shift command', true, 'NCAPS SHIFT command'],
        ['rshift', true, 'NCAPS SHIFT'],
        ['rshift', false, 'SHIFT'],
        ['rightshift', true, 'NCAPS SHIFT'],
        ['riGhtsHift', true, 'NCAPS SHIFT'],
        ['LEFTCONTROL', true, 'NCAPS LCTRL'],
        ['RCONTROL', true, 'NCAPS RCTRL'],
        ['leftoption', true, 'NCAPS LALT'],
        ['loption', true, 'NCAPS LALT'],
        ['rightoption', true, 'NCAPS RALT'],
        ['roption', true, 'NCAPS RALT'],
      ].forEach(function (values) {
        it(('should convert "' + values[0] + '"').padEnd(36, " ") + 'to "' + values[2] + '"', async function () {
          const result = sut.createKmnModifier(values[0] as string, values[1] as boolean);
          assert.equal(result, values[2]);
        });
      });
    });

    describe('Xkb-kmn: isAcceptableKeymanModifier ', function () {
      const sut = new XkbToKmnConverter(compilerTestCallbacks, compilerTestOptions);
      [
        ['NCAPS', true],
        ['NxCAPS', false],
        ['SHIFT', true],
        ['ALT', true],
        ['RALT', true],
        ['LALT', true],
        ['CTRL', true],
        ['LCTRL', true],
        ['RCTRL', true],
        ['LCTRL CAPS', true],
        ['LCTRL X', false],
        ['', true],
        [null, false],
      ].forEach(function (values) {
        it(("isAcceptableKeymanModifier(" + values[0] + ")").padEnd(38, " ") + ' should return ' + values[1], async function () {
          const result = sut.isAcceptableKeymanModifier(values[0] as string);
          assert.equal(result, values[1]);
        });
      });
    });

    describe('isAcceptableKeymanModifier ', function () {
      const sut = new XkbToKmnConverter(compilerTestCallbacks, compilerTestOptions);
      [
        ['NCAPS', true],
        ['NxCAPS', false],
        ['SHIFT', true],
        ['ALT', true],
        ['RALT', true],
        ['LALT', true],
        ['CTRL', true],
        ['LCTRL', true],
        ['RCTRL', true],
        ['LCTRL CAPS', true],
        ['LCTRL X', false],
        ['', true],
        [null, false],
      ].forEach(function (values) {
        it(("isAcceptableKeymanModifier(" + values[0] + ")").padEnd(38, " ") + ' should return ' + values[1], async function () {
          const result = sut.isAcceptableKeymanModifier(values[0] as string);
          assert.equal(result, values[1]);
        });
      });
    });

    describe('checkIfCapsIsUsed ', function () {
      const sut = new XkbToKmnConverter(compilerTestCallbacks, compilerTestOptions);
      [
        [[['caps', 'xxx'], ['yyy']], true],
        [[['Caps', 'xxx'], ['yyy']], true],
        [[['CaPs', 'xxx'], ['yyy']], true],
        [[['Caps?', 'xxx'], ['yyy']], false],
        [[['zzz', 'xxx'], ['Caps?']], false],
        [[['caps?', 'xxx'], ['yyy']], false],
        [[['zzz', 'xxx'], ['yyy']], false],
        [[['shift', 'xxx'], ['caps']], true],
        [[['shift', 'caps'], ['yyy']], true],
        [[['caps', 'xxx'], ['caps']], true],
        [[['', 'someWordWithCaps'], ['']], false],
        [null, false],
        [[], false],
        [[['', ''], ['']], false],
        [[[' ', ' '], [' ']], false],
      ].forEach(function (values) {
        it(("checkIfCapsIsUsed(" + values[0] + ")").padEnd(40, " ") + "should return " + "'" + values[1] + "'", async function () {
          const result = sut.checkIfCapsIsUsed(values[0] as string[][]);
          assert.isTrue(result === values[1]);
        });
      });
    });

    describe('Xkb-kmn: checkIfCapsIsUsed ', function () {
      const sut = new XkbToKmnConverter(compilerTestCallbacks, compilerTestOptions);
      [
        [[['caps', 'xxx'], ['yyy']], true],
        [[['Caps', 'xxx'], ['yyy']], true],
        [[['CaPs', 'xxx'], ['yyy']], true],
        [[['Caps?', 'xxx'], ['yyy']], false],
        [[['zzz', 'xxx'], ['Caps?']], false],
        [[['caps?', 'xxx'], ['yyy']], false],
        [[['zzz', 'xxx'], ['yyy']], false],
        [[['shift', 'xxx'], ['caps']], true],
        [[['shift', 'caps'], ['yyy']], true],
        [[['caps', 'xxx'], ['caps']], true],
        [[['', 'someWordWithCaps'], ['']], false],
        [null, false],
        [[], false],
        [[['', ''], ['']], false],
        [[[' ', ' '], [' ']], false],
      ].forEach(function (values) {
        it(("checkIfCapsIsUsed(" + values[0] + ")").padEnd(40, " ") + "should return " + "'" + values[1] + "'", async function () {
      /    const result = sut.checkIfCapsIsUsed(values[0] as string[][]);
          assert.isTrue(result === values[1]);
        });
      });
    });

    describe('Xkb-kmn: createRuleData ', function () {
      const sut = new XkbToKmnConverter(compilerTestCallbacks, compilerTestOptions);
      const sutR = new XkbFileReader(compilerTestCallbacks);
      [
        [
          ['../data/tests-xkb-kmn/Test_C0.keylayout'],
          [new Rule("C0", '', '', 0, 0, '', '', 0, 0, 'NCAPS', 'K_A', new TextEncoder().encode('a')),
          new Rule("C0", '', '', 0, 0, '', '', 0, 0, 'CAPS', 'K_A', new TextEncoder().encode('A')),
          new Rule("C0", '', '', 0, 0, '', '', 0, 0, 'NCAPS', 'K_S', new TextEncoder().encode('s')),
          new Rule("C0", '', '', 0, 0, '', '', 0, 0, 'NCAPS', 'K_D', new TextEncoder().encode('d'))]
        ],
        [
          ['../data/tests-xkb-kmn/Test_C1.keylayout'],
          [new Rule("C1", '', '', 0, 0, '', '', 0, 0, 'NCAPS', 'K_S', new TextEncoder().encode('s')),
          new Rule("C1", '', '', 0, 0, '', '', 0, 0, 'CAPS', 'K_S', new TextEncoder().encode('S'))]
        ],
        [
          ['../data/tests-xkb-kmn/Test_C2.keylayout'],
          [new Rule("C2", '', '', 0, 0, 'NCAPS', 'K_U', 1, 1, 'CAPS', 'K_A', new TextEncoder().encode('Â'))],
        ],
        [
          ['../data/tests-xkb-kmn/Test_C3.keylayout'],
          [new Rule("C3", 'NCAPS SHIFT', 'K_D', 2, 1, 'NCAPS', 'K_U', 1, 2, 'CAPS', 'K_A', new TextEncoder().encode('Â'))]
        ],

        [
          ['../data/tests-xkb-kmn/Test_C3_several.keylayout'],
          [new Rule("C3", 'NCAPS RALT', 'K_8', 3, 1, 'CAPS', 'K_U', 1, 3, 'NCAPS', 'K_A', new TextEncoder().encode('â')),
          new Rule("C3", 'NCAPS RALT', 'K_8', 3, 0, 'CAPS', 'K_U', 1, 0, 'NCAPS RALT', 'K_A', new TextEncoder().encode('â')),
          new Rule("C3", 'NCAPS RALT', 'K_8', 3, 0, 'NCAPS RALT', 'K_U', 2, 2, 'NCAPS', 'K_A', new TextEncoder().encode('â')),
          new Rule("C3", 'NCAPS RALT', 'K_8', 3, 0, 'NCAPS RALT', 'K_U', 2, 0, 'NCAPS RALT', 'K_A', new TextEncoder().encode('â'))]
        ],
        [
          ['../data/tests-xkb-kmn/Test_C0_C1_C2_C3.keylayout'],
          [new Rule("C0", '', '', 0, 0, '', '', 0, 0, 'CAPS', 'K_A', new TextEncoder().encode('A')),
          new Rule("C2", '', '', 0, 0, 'NCAPS RALT', 'K_EQUAL', 1, 1, 'CAPS', 'K_D', new TextEncoder().encode('Â')),
          new Rule("C1", '', '', 0, 0, '', '', 0, 0, 'CAPS', 'K_S', new TextEncoder().encode('S')),
          new Rule("C1", '', '', 0, 0, '', '', 0, 0, 'NCAPS RALT', 'K_U', new TextEncoder().encode('S')),
          new Rule("C3", 'NCAPS RALT', 'K_8', 6, 1, 'CAPS', 'K_S', 2, 6, 'CAPS', 'K_D', new TextEncoder().encode('Â')),
          new Rule("C3", 'NCAPS RALT', 'K_8', 6, 0, 'CAPS', 'K_U', 3, 3, 'CAPS', 'K_D', new TextEncoder().encode('Â')),
          new Rule("C3", 'NCAPS RALT', 'K_8', 6, 0, 'NCAPS RALT', 'K_S', 4, 4, 'CAPS', 'K_D', new TextEncoder().encode('Â')),
          new Rule("C3", 'NCAPS RALT', 'K_8', 6, 0, 'NCAPS RALT', 'K_U', 5, 5, 'CAPS', 'K_D', new TextEncoder().encode('Â')),
          new Rule("C1", '', '', 0, 0, '', '', 0, 0, 'CAPS', 'K_S', new TextEncoder().encode('S')),
          new Rule("C1", '', '', 0, 0, '', '', 0, 0, 'NCAPS RALT', 'K_U', new TextEncoder().encode('S')),
          new Rule("C3", 'NCAPS RALT', 'K_8', 6, 0, 'CAPS', 'K_S', 2, 0, 'CAPS', 'K_D', new TextEncoder().encode('Â')),
          new Rule("C3", 'NCAPS RALT', 'K_8', 6, 0, 'CAPS', 'K_U', 3, 0, 'CAPS', 'K_D', new TextEncoder().encode('Â')),
          new Rule("C3", 'NCAPS RALT', 'K_8', 6, 0, 'NCAPS RALT', 'K_S', 4, 0, 'CAPS', 'K_D', new TextEncoder().encode('Â')),
          new Rule("C3", 'NCAPS RALT', 'K_8', 6, 0, 'NCAPS RALT', 'K_U', 5, 0, 'CAPS', 'K_D', new TextEncoder().encode('Â')),
          new Rule("C1", '', '', 0, 0, '', '', 0, 0, 'CAPS', 'K_U', new TextEncoder().encode('U')),]
        ],
      ].forEach(function (values: any) {
        it('data of \'' + values[0] + "' passed into createRuleData() " + 'should create an array of rules', async function () {
          const inputFilename = makePathToFixture(values[0][0]);
          const read = sutR.read(compilerTestCallbacks.loadFile(inputFilename));
          const processedData = sut.convertBound.convert(read, inputFilename.replace(/\.keylayout$/, '.kmn'));
          assert.deepEqual(processedData.rules[0], values[1][0]);
        });
      });
    });
  */

});
