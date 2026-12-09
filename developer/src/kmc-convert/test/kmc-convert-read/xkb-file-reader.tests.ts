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
import { compilerTestCallbacks/*, compilerTestOptions*/, makePathToFixture } from './../helpers/index.js';
import { XkbFileReader, Xkb_DataObject } from '../../src/kmc-convert-read/xkb-file-reader.js';
//import { /*ActionStateOutput, */ XkbToKmnConverter } from '../../src/kmc-convert-convert/xkb-to-kmn-converter.js';


describe('XkbFileReader', function () {

  before(function () {
    compilerTestCallbacks.clear();
  });

  describe('Xkb-kmn: validate', function () {

    const part_key_single = 'key<AC01>{type[group1]="FOUR_LEVEL_ALPHABETIC",symbols[Group1]=[a,A,ae,AE]';
    const part_key_multiple = 'key<AC01>{type[group1]="FOUR_LEVEL_ALPHABETIC",type[group2]="ALPHABETIC",symbols[Group1]=[a,A,ae,AE],symbols[Group3]=[q,Q]';
    const part_key_single_nokey = '<AC01>{type[group1]="FOUR_LEVEL_ALPHABETIC",symbols[Group1]=[a,A,ae,AE]';
    const part_key_multiple_nokey = '<AC01>{type[group1]="FOUR_LEVEL_ALPHABETIC",type[group2]="ALPHABETIC",symbols[Group1]=[a,A,ae,AE],symbols[Group3]=[q,Q]';
    const part_end = '};';

    const sutR = new XkbFileReader(compilerTestCallbacks);

    [
      // correct text: return true
      ['string with single group', part_key_single_nokey + part_end, true],
      ['string with single group', part_key_single + part_end, true],
      ['string with multiple groups', part_key_multiple_nokey + part_end, true],
      ['string with multiple groups', part_key_multiple + part_end, true],
      ['correct string ', 'key<AC01>{type[group1]="FOUR_LEVEL_ALPHABETIC",symbols[Group1]=[a,A,ae,AE]};' + part_end, true],
      ['string with missing type ', 'key<AC01>{symbols[Group1]=[a,A,ae,AE]};' + part_end, true],

      // incorrect text: return false
      ['string with missing type word ', 'key<AC01>{[group1]="FOUR_LEVEL_ALPHABETIC",symbols[Group1]=[a,A,ae,AE]};' + part_end, false],
      ['string with missing symbols ', 'key<AC01>{type[group1]="FOUR_LEVEL_ALPHABETIC",[Group1]=[a,A,ae,AE]};' + part_end, false],
      ['string with missing group ', 'key<AC01>{type[]="FOUR_LEVEL_ALPHABETIC",symbols[Group1]=[a,A,ae,AE]};' + part_end, false],
      ['string with missing Group ', 'key<AC01>{type[group1]="FOUR_LEVEL_ALPHABETIC",symbols[]=[a,A,ae,AE]};' + part_end, false],
      ['string with missing number in group ', 'key<AC01>{type[group]="FOUR_LEVEL_ALPHABETIC",symbols[Group1]=[a,A,ae,AE]};' + part_end, false],
      ['string with missing number in Group ', 'key<AC01>{type[group1]="FOUR_LEVEL_ALPHABETIC",symbols[Group]=[a,A,ae,AE]};' + part_end, false],
      ['string with missing level ', 'key<AC01>{type[group1]="",symbols[Group1]=[a,A,ae,AE]};' + part_end, false],
      ['string with missing level ', 'key<AC01>{type[group1]=,symbols[Group1]=[a,A,ae,AE]};' + part_end, false],
      ['string with missing { bracket ', 'key<AC01>type[group1]="FOUR_LEVEL_ALPHABETIC",symbols[Group1]=[a,A,ae,AE]};' + part_end, false],
      ['string with missing } bracket ', 'key<AC01>{type[group1]="FOUR_LEVEL_ALPHABETIC",symbols[Group1]=[a,A,ae,AE];' + part_end, false],
      ['string with missing [group bracket ', 'key<AC01>{typegroup1]="FOUR_LEVEL_ALPHABETIC",symbols[Group1]=[a,A,ae,AE]};' + part_end, false],
      ['string with missing group] bracket ', 'key<AC01>{type[group1="FOUR_LEVEL_ALPHABETIC",symbols[Group1]=[a,A,ae,AE]};' + part_end, false],
      ['string with missing [Group bracket ', 'key<AC01>{type[group1]="FOUR_LEVEL_ALPHABETIC",symbolsGroup1]=[a,A,ae,AE]};' + part_end, false],
      ['string with missing Group] bracket ', 'key<AC01>{type[group1]="FOUR_LEVEL_ALPHABETIC",symbols[Group1=[a,A,ae,AE]};' + part_end, false],
      ['string with missing [symbols bracket ', 'key<AC01>{type[group1]="FOUR_LEVEL_ALPHABETIC",symbols[Group1]=a,A,ae,AE]};' + part_end, false],
      ['string with missing symbols] bracket ', 'key<AC01>{type[group1]="FOUR_LEVEL_ALPHABETIC",symbols[Group1]=[a,A,ae,AE};' + part_end, false],
      ['string with missing symbols ', 'key<AC01>{type[group1]="FOUR_LEVEL_ALPHABETIC",symbols[Group1]=};' + part_end, false],
      ['string with empty symbols ', 'key<AC01>{type[group1]="FOUR_LEVEL_ALPHABETIC",symbols[Group1]=[]};' + part_end, false],
      ['string with missing symbol ending bracket', 'key<AC01>{type[group1]="FOUR_LEVEL_ALPHABETIC",symbols[Group1]=[a,A,ae,AE;' + part_end, false],
      ['string with missing text for key definitions', part_end, false],
      ['empty string', '', false],
      ['null', null, false,],
      ['undefined', undefined, false,],
      ['string with unknown text', 'someUnknowntext', false],
      ['string with spaces', 'key<AC01>{type[group1] = "FOUR_LEVEL_ALPHABETIC",symbols[Group1]=[a,A,ae,AE]};' + part_end, false],

    ].forEach(function (files) {
      it(files[0] + " should return: " + files[2], async function () {

        const inputData: Xkb_DataObject = {
          xkb_symbols: files[1] as string,
          input: files[1] as string,
          keyDefinitionLines: files[1] ? [files[1] as string] : [],
          groups: ['German'],
          xkb_keycodes: '',
          xkb_compatibility: '',
          xkb_types: ' '
        };

        const out = sutR.validate(inputData, 'filename');
        assert.strictEqual(out, files[2]);
      });
    });
  });

  describe("Xkb-kmn: read() ", function () {
    const sutR = new XkbFileReader(compilerTestCallbacks);

    [
      ['../data/tests-xkb-kmn/XKB_complete.xkb', true],
      ['', false],
      [' ', false],
      ['../data|Test.xkb', false],
      ['unavailable.xkb', false],
    ].forEach(function (files) {
      it(files[0] + " should return: " + files[1], async function () {
        const result = sutR.read(compilerTestCallbacks.loadFile(makePathToFixture(files[0] as string)));
        assert.strictEqual(Boolean(result), files[1] as boolean);
      });
    });

  });

});
