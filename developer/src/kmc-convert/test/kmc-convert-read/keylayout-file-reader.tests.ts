/*
 * Keyman is copyright (C) SIL Global. MIT License.
 *
 * Created by S. Schmitt on 2025-05-12
 *
 * Tests for KeylayoutFileReader
 *
 */

import 'mocha';
import { assert } from 'chai';
import { compilerTestCallbacks, makePathToFixture } from './../helpers/index.js';
import { KeylayoutFileReader } from '../../src/kmc-convert-read/keylayout-file-reader.js';
import { Keylayout } from "@keymanapp/developer-utils";

describe('keylayout-file-reader', function () {

  before(function () {
    compilerTestCallbacks.clear();
  });

  describe("keylayout-file-reader - read() ", function () {
    const sutR = new KeylayoutFileReader(compilerTestCallbacks);

    it('read() should return filled array on correct input', async function () {
      const inputFilename = makePathToFixture('../data/tests-keylayout-kmn/Test.keylayout');
      const result = sutR.read(compilerTestCallbacks.loadFile(inputFilename));
      assert.isNotEmpty(result);
    });

    it('read() should return empty array on empty input', async function () {
      const result = sutR.read(compilerTestCallbacks.loadFile(""));
      assert.isNull(result);
    });

    it('read() should return empty array on space as input', async function () {
      const result = sutR.read(compilerTestCallbacks.loadFile(" "));
      assert.isNull(result);
    });

    it('read() should return empty array on unavailable file name', async function () {
      const inputFilenameUnavailable = makePathToFixture('../data/tests-keylayout-kmn/X.keylayout');
      const result = sutR.read(compilerTestCallbacks.loadFile(inputFilenameUnavailable));
      assert.isNull(result);
    });

    it('read() should return empty array on typo in path', async function () {
      const result = sutR.read(compilerTestCallbacks.loadFile(makePathToFixture('../data|Test.keylayout')));
      assert.isNull(result);
    });
  });

  describe("keylayout-file-reader - validate() ", function () {

    it('validate() should return true on correct inputfile', async function () {
      const sutR = new KeylayoutFileReader(compilerTestCallbacks);
      const inputFilename = makePathToFixture('../data/tests-keylayout-kmn/Test.keylayout');
      const result: Keylayout.KeylayoutXMLSourceFile | null = sutR.read(compilerTestCallbacks.loadFile(inputFilename));
      const validated = sutR.validate(result as Keylayout.KeylayoutXMLSourceFile, inputFilename);
      assert.isTrue(validated);
    });

    it('validate() should return false on inputfile with unknown tags', async function () {
      const sutR = new KeylayoutFileReader(compilerTestCallbacks);
      const inputFilename = makePathToFixture('../data/tests-keylayout-kmn/Test_unknownTags.keylayout');
      const result: Keylayout.KeylayoutXMLSourceFile | null = sutR.read(compilerTestCallbacks.loadFile(inputFilename));
      const validated = sutR.validate(result as Keylayout.KeylayoutXMLSourceFile, inputFilename);
      assert.isFalse(validated);
    });

    it('validate() should return false on inputfile with additional tags', async function () {
      const sutR = new KeylayoutFileReader(compilerTestCallbacks);
      const inputFilename = makePathToFixture('../data/tests-keylayout-kmn/Test_additionalTags.keylayout');
      const result: Keylayout.KeylayoutXMLSourceFile | null = sutR.read(compilerTestCallbacks.loadFile(inputFilename));
      const validated = sutR.validate(result as Keylayout.KeylayoutXMLSourceFile, inputFilename);
      assert.isFalse(validated);
    });

    it('validate() should return false on inputfile with missing tags', async function () {
      const sutR = new KeylayoutFileReader(compilerTestCallbacks);
      const inputFilename = makePathToFixture('../data/tests-keylayout-kmn/Test_missingTags.keylayout');
      const result: Keylayout.KeylayoutXMLSourceFile | null = sutR.read(compilerTestCallbacks.loadFile(inputFilename));
      const validated = sutR.validate(result as Keylayout.KeylayoutXMLSourceFile, inputFilename);
      assert.isFalse(validated);
    });

    it('validate() should return false on no entries in action-when', async function () {
      const sutR = new KeylayoutFileReader(compilerTestCallbacks);
      const inputFilename = makePathToFixture('../data/tests-keylayout-kmn/Test_noActionWhen.keylayout');
      const result: Keylayout.KeylayoutXMLSourceFile | null = sutR.read(compilerTestCallbacks.loadFile(inputFilename));
      const validated = sutR.validate(result as Keylayout.KeylayoutXMLSourceFile, inputFilename);
      assert.isFalse(validated);
    });

    it('validate() should return false on null as input', async function () {
      const sutR = new KeylayoutFileReader(compilerTestCallbacks);
      const inputFilename = makePathToFixture('../data/tests-keylayout-kmn/Test_noActionWhen.keylayout');
      const validated = sutR.validate(null, inputFilename);
      assert.isFalse(validated);
    });

    it('validate() should return false on undefined as input', async function () {
      const sutR = new KeylayoutFileReader(compilerTestCallbacks);
      const inputFilename = makePathToFixture('../data/tests-keylayout-kmn/Test_noActionWhen.keylayout');
      const validated = sutR.validate(undefined, inputFilename);
      assert.isFalse(validated);
    });

  });

  describe('keylayout-file-reader - findMapIndexinKeymap()', function () {
    const keyMapSelect: Keylayout.KL_KeyMapSelect = {
      mapIndex: '',
      modifier: []
    };

    keyMapSelect.modifier.push({ keys: 'caps' });
    keyMapSelect.modifier.push({ keys: 'rightOption' });
    keyMapSelect.modifier.push({ keys: 'rightShift caps' });

    const sutR = new KeylayoutFileReader(compilerTestCallbacks);
    const inputFilename = makePathToFixture('../data/tests-keylayout-kmn/Test.keylayout');
    const jsonO: Keylayout.KeylayoutXMLSourceFile | null = sutR.read(compilerTestCallbacks.loadFile(inputFilename));
    [
      ['0', true],
      ['7', true],
      ['999', false],
      ['A', false],
      [123, false],
      ['', false],
      [null, false],
      [undefined, false],
    ].forEach(function (values) {
      it(("findMapIndexinKeymap(keyMapSelect.mapIndex = '" + values[0] + "')").padEnd(40, " ") + "should return " + "'" + values[1] + "'", async function () {
        keyMapSelect.mapIndex = values[0] as string;
        const result = sutR.unitTestEndpoints.findMapIndexinKeymap(jsonO as Keylayout.KeylayoutXMLSourceFile, keyMapSelect);
        assert.isTrue(result === values[1]);
      });
    });
  });

  describe('keylayout-file-reader - findIndexinKeymapSelect() ', function () {
    const keyMap: Keylayout.KL_KeyMap = {
      index: '',
      key: []
    };
    keyMap.key.push({ code: '0', output: 'A' });
    keyMap.key.push({ code: '1', action: 'S' });
    keyMap.key.push({ code: '2', output: 'D' });

    const sutR = new KeylayoutFileReader(compilerTestCallbacks);
    const inputFilename = makePathToFixture('../data/tests-keylayout-kmn/Test.keylayout');
    const jsonO: Keylayout.KeylayoutXMLSourceFile | null = sutR.read(compilerTestCallbacks.loadFile(inputFilename));
    [
      ['0', true],
      ['7', true],
      ['999', false],
      ['A', false],
      [123, false],
      ['', false],
      [null, false],
      [undefined, false],
    ].forEach(function (values) {
      it(("findIndexinKeymapSelect(keyMap.index = '" + values[0] + "')").padEnd(40, " ") + "should return " + "'" + values[1] + "'", async function () {
        keyMap.index = values[0] as string;
        const result = sutR.unitTestEndpoints.findIndexinKeymapSelect(jsonO as Keylayout.KeylayoutXMLSourceFile, keyMap);
        assert.isTrue(result === values[1]);
      });
    });
  });

  describe('keylayout-file-reader - checkForCorrespondingElements() ', function () {
    const sutR = new KeylayoutFileReader(compilerTestCallbacks);
    [
      ['../data/tests-keylayout-kmn/Test.keylayout', true],
      ['../data/tests-keylayout-kmn/Test_sameKeyMapAndKeyMapselectAndJisERROR.keylayout', true],
      ['../data/tests-keylayout-kmn/Test_moreKeymapSelectThanKeymapERROR.keylayout', false],
      ['../data/tests-keylayout-kmn/Test_moreKeyMapThanKeyMapselectERROR.keylayout', false],
      ['../data/tests-keylayout-kmn/Test_moreKeyMapThanKeyMapselectAndJisERROR.keylayout', false],
    ].forEach(function (values) {
      it(("checkForCorrespondingElements in " + values[0]).padEnd(40, " ") + " should return " + "'" + values[1] + "'", async function () {
        const jsonO: Keylayout.KeylayoutXMLSourceFile | null = sutR.read(compilerTestCallbacks.loadFile(makePathToFixture(values[0] as string)));
        const result = sutR.unitTestEndpoints.checkForCorrespondingElements(jsonO as Keylayout.KeylayoutXMLSourceFile);
        assert.isTrue(result === values[1]);
      });
    });
  });

});


