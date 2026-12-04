/*
 * Keyman is copyright (C) SIL Global. MIT License.
 *
 * Created by Dr Mark C. Sinclair on 2026-09-24
 *
 * Tests for KMC KMN Next Generation Semantic Model Builder (KmxBuilder)
 */

import 'mocha';
import { assert } from 'chai';
import { ASTNode } from '../../src/ng-compiler/tree-construction.js';
import { CompGroup, CompKey, CompStore, KmxBuilder } from '../../src/ng-compiler/kmx-builder.js';
import { existsSync } from 'node:fs';
import { baselineKeyboardNames, PATH_TO_BASELINE} from './keyboard-names.js';
import { readFile } from './token-buffer.tests.js';
import { TokenBuffer } from '../../src/ng-compiler/token-buffer.js';
import { Parser } from '../../src/ng-compiler/kmn-analyzer.js';
import { DwFileVersion, DwFlags, DwSystemID } from '../../src/ng-compiler/kmx-constants.js';
import { stringToTokenBuffer } from '../../src/ng-compiler/token-buffer.js';
import { NodeType } from '../../src/ng-compiler/node-type.js';

let tokenBuffer: TokenBuffer = null;
let root: ASTNode            = null;
let stores: ASTNode          = null;

describe("KmxBuilder Tests", () => {
  describe("KmxBuilder", () => {
    it("can construct a KmxBuilder", () => {
      root = new ASTNode();
      const builder = new KmxBuilder(root);
      assert.isNotNull(builder);
    });
    describe("KmxBuilder.build", () => {
      beforeEach(() => {
        root   = new ASTNode();
        stores = new ASTNode(NodeType.STORES)
        root.addChild(stores);
      });
      it("always adds required demprecated COMP_STOREs", () => {
        const builder = new KmxBuilder(root);
        builder.build();
        assert.isTrue(compStoreMatch(builder, DwSystemID.TSS_CUSTOMKEYMANEDITION, '', '0'));
        assert.isTrue(compStoreMatch(builder, DwSystemID.TSS_CUSTOMKEYMANEDITIONNAME, '', 'Keyman'));
        assert.equal(builder['model'].cxStoreArray, 2);
      });
    });
    describe("KmxBuilder.buildStores", () => {
      beforeEach(() => {
        root = new ASTNode();
      });
      it("can handle a NAME store", () => {
        tokenBuffer   = stringToTokenBuffer('store(&name) \'my keyboard\'');
        const parser  = new Parser(tokenBuffer);
        root          = parser.parse();
        const builder = new KmxBuilder(root);
        builder['buildStores']();
        assert.isTrue(compStoreMatch(builder, DwSystemID.TSS_NAME, '&name', "'my keyboard'"));
        assert.equal(builder['model'].cxStoreArray, 1);
        assert.equal(builder['model'].storeNames.get('&name'), 0);
      });
      it("can handle a VERSION store", () => {
        tokenBuffer   = stringToTokenBuffer('store(&version) \'6.0\'');
        const parser  = new Parser(tokenBuffer);
        root          = parser.parse();
        const builder = new KmxBuilder(root);
        builder['buildStores']();
        assert.equal(builder['model'].dwFileVersion, DwFileVersion.VERSION_60);
        assert.isTrue(compStoreMatch(builder, DwSystemID.TSS_VERSION, '&version', "'6.0'"));
        assert.equal(builder['model'].cxStoreArray, 1);
        assert.equal(builder['model'].storeNames.get('&version'), 0);
      });
      it("can handle no caps locks stores", () => {
        tokenBuffer   = stringToTokenBuffer('');
        const parser  = new Parser(tokenBuffer);
        root          = parser.parse();
        const builder = new KmxBuilder(root);
        builder['buildStores']();
        assert.equal(builder['model'].dwFlags, 0x0);
        assert.equal(builder['model'].cxStoreArray, 0);
      });
      it("can handle a SHIFTFREESCAPS store", () => {
        tokenBuffer   = stringToTokenBuffer('store(&shiftfreescaps) "1"');
        const parser  = new Parser(tokenBuffer);
        root          = parser.parse();
        const builder = new KmxBuilder(root);
        builder['buildStores']();
        assert.equal(builder['model'].dwFlags, DwFlags.KF_SHIFTFREESCAPS);
        assert.isTrue(compStoreMatch(builder, DwSystemID.TSS_SHIFTFREESCAPS, '&shiftfreescaps', '"1"'));
        assert.equal(builder['model'].cxStoreArray, 1);
        assert.equal(builder['model'].storeNames.get('&shiftfreescaps'), 0);
      });
      it("can handle a SHIFTFREESCAPS store (invalid value)", () => {
        tokenBuffer   = stringToTokenBuffer('store(&shiftfreescaps) "2"');
        const parser  = new Parser(tokenBuffer);
        root          = parser.parse();
        const builder = new KmxBuilder(root);
        builder['buildStores']();
        assert.equal(builder['model'].dwFlags, 0x0);
        assert.isTrue(compStoreMatch(builder, DwSystemID.TSS_SHIFTFREESCAPS, '&shiftfreescaps', '"2"'));
        assert.equal(builder['model'].cxStoreArray, 1);
        assert.equal(builder['model'].storeNames.get('&shiftfreescaps'), 0);
      });
      it("can handle a SHIFTFREESCAPS store (no value)", () => {
        tokenBuffer   = stringToTokenBuffer('store(&shiftfreescaps)');
        const parser  = new Parser(tokenBuffer);
        root          = parser.parse();
        const builder = new KmxBuilder(root);
        builder['buildStores']();
        assert.equal(builder['model'].dwFlags, 0x0);
        assert.isTrue(compStoreMatch(builder, DwSystemID.TSS_SHIFTFREESCAPS, '&shiftfreescaps', ''));
        assert.equal(builder['model'].cxStoreArray, 1);
        assert.equal(builder['model'].storeNames.get('&shiftfreescaps'), 0);
      });
      it("can handle a CAPSONONLY store", () => {
        tokenBuffer   = stringToTokenBuffer('store(&capsononly) "1"');
        const parser  = new Parser(tokenBuffer);
        root          = parser.parse();
        const builder = new KmxBuilder(root);
        builder['buildStores']();
        assert.equal(builder['model'].dwFlags, DwFlags.KF_CAPSONONLY);
        assert.isTrue(compStoreMatch(builder, DwSystemID.TSS_CAPSONONLY, '&capsononly', '"1"'));
        assert.equal(builder['model'].cxStoreArray, 1);
        assert.equal(builder['model'].storeNames.get('&capsononly'), 0);
      });
      it("can handle a CAPSONONLY store (invalid value)", () => {
        tokenBuffer   = stringToTokenBuffer('store(&capsononly) "2"');
        const parser  = new Parser(tokenBuffer);
        root          = parser.parse();
        const builder = new KmxBuilder(root);
        builder['buildStores']();
        assert.equal(builder['model'].dwFlags, 0x0);
        assert.isTrue(compStoreMatch(builder, DwSystemID.TSS_CAPSONONLY, '&capsononly', '"2"'));
        assert.equal(builder['model'].cxStoreArray, 1);
        assert.equal(builder['model'].storeNames.get('&capsononly'), 0);
      });
      it("can handle a CAPSONONLY store (no value)", () => {
        tokenBuffer   = stringToTokenBuffer('store(&capsononly)');
        const parser  = new Parser(tokenBuffer);
        root          = parser.parse();
        const builder = new KmxBuilder(root);
        builder['buildStores']();
        assert.equal(builder['model'].dwFlags, 0x0);
        assert.isTrue(compStoreMatch(builder, DwSystemID.TSS_CAPSONONLY, '&capsononly', ''));
        assert.equal(builder['model'].cxStoreArray, 1);
        assert.equal(builder['model'].storeNames.get('&capsononly'), 0);
      });
      it("can handle a CAPSALWAYSOFF store", () => {
        tokenBuffer   = stringToTokenBuffer('store(&capsalwaysoff) "1"');
        const parser  = new Parser(tokenBuffer);
        root          = parser.parse();
        const builder = new KmxBuilder(root);
        builder['buildStores']();
        assert.equal(builder['model'].dwFlags, DwFlags.KF_CAPSALWAYSOFF);
        assert.isTrue(compStoreMatch(builder, DwSystemID.TSS_CAPSALWAYSOFF, '&capsalwaysoff', '"1"'));
        assert.equal(builder['model'].cxStoreArray, 1);
        assert.equal(builder['model'].storeNames.get('&capsalwaysoff'), 0);
      });
      it("can handle a CAPSALWAYSOFF store (invalid value)", () => {
        tokenBuffer   = stringToTokenBuffer('store(&capsalwaysoff) "2"');
        const parser  = new Parser(tokenBuffer);
        root          = parser.parse();
        const builder = new KmxBuilder(root);
        builder['buildStores']();
        assert.equal(builder['model'].dwFlags, 0x0);
        assert.isTrue(compStoreMatch(builder, DwSystemID.TSS_CAPSALWAYSOFF, '&capsalwaysoff', '"2"'));
        assert.equal(builder['model'].cxStoreArray, 1);
        assert.equal(builder['model'].storeNames.get('&capsalwaysoff'), 0);
      });
      it("can handle a CAPSALWAYSOFF store (no value)", () => {
        tokenBuffer   = stringToTokenBuffer('store(&capsalwaysoff)');
        const parser  = new Parser(tokenBuffer);
        root          = parser.parse();
        const builder = new KmxBuilder(root);
        builder['buildStores']();
        assert.equal(builder['model'].dwFlags, 0x0);
        assert.isTrue(compStoreMatch(builder, DwSystemID.TSS_CAPSALWAYSOFF, '&capsalwaysoff', ''));
        assert.equal(builder['model'].cxStoreArray, 1);
        assert.equal(builder['model'].storeNames.get('&capsalwaysoff'), 0);
      });
      it("can handle a HOTKEY store (keycode)", () => {
        tokenBuffer   = stringToTokenBuffer('store(&hotkey) [K_A]');
        const parser  = new Parser(tokenBuffer);
        root          = parser.parse();
        const builder = new KmxBuilder(root);
        builder['buildStores']();
        assert.equal(builder['model'].dwHotKey, 0x41);
        assert.isTrue(compStoreMatch(builder, DwSystemID.TSS_HOTKEY, '&hotkey', '[K_A]'));
        assert.equal(builder['model'].cxStoreArray, 1);
        assert.equal(builder['model'].storeNames.get('&hotkey'), 0);
      });
      it("can handle a HOTKEY store (ALT and keycode)", () => {
        tokenBuffer   = stringToTokenBuffer('store(&hotkey) [ALT K_A]');
        const parser  = new Parser(tokenBuffer);
        root          = parser.parse();
        const builder = new KmxBuilder(root);
        builder['buildStores']();
        assert.equal(builder['model'].dwHotKey, 0x10041); // K_A|DwHotKey.HK_ALT
        assert.isTrue(compStoreMatch(builder, DwSystemID.TSS_HOTKEY, '&hotkey', '[ALT K_A]'));
        assert.equal(builder['model'].cxStoreArray, 1);
        assert.equal(builder['model'].storeNames.get('&hotkey'), 0)
      });
      it("can handle a HOTKEY store (CTRL and keycode)", () => {
        tokenBuffer   = stringToTokenBuffer('store(&hotkey) [CTRL K_A]');
        const parser  = new Parser(tokenBuffer);
        root          = parser.parse();
        const builder = new KmxBuilder(root);
        builder['buildStores']();
        assert.equal(builder['model'].dwHotKey, 0x20041); // K_A|DwHotKey.HK_CTRL
        assert.isTrue(compStoreMatch(builder, DwSystemID.TSS_HOTKEY, '&hotkey', '[CTRL K_A]'));
        assert.equal(builder['model'].cxStoreArray, 1);
        assert.equal(builder['model'].storeNames.get('&hotkey'), 0);
      });
      it("can handle a HOTKEY store (SHIFT and keycode)", () => {
        tokenBuffer   = stringToTokenBuffer('store(&hotkey) [SHIFT K_A]');
        const parser  = new Parser(tokenBuffer);
        root          = parser.parse();
        const builder = new KmxBuilder(root);
        builder['buildStores']();
        assert.equal(builder['model'].dwHotKey, 0x40041); // K_A|DwHotKey.HK_SHIFT
        assert.isTrue(compStoreMatch(builder, DwSystemID.TSS_HOTKEY, '&hotkey', '[SHIFT K_A]'));
        assert.equal(builder['model'].cxStoreArray, 1);
        assert.equal(builder['model'].storeNames.get('&hotkey'), 0);
      });
      it("can handle a HOTKEY store (string wrapped virtual key)", () => {
        tokenBuffer   = stringToTokenBuffer('store(&hotkey) "[K_A]"');
        const parser  = new Parser(tokenBuffer);
        root          = parser.parse();
        const builder = new KmxBuilder(root);
        builder['buildStores']();
        assert.equal(builder['model'].dwHotKey, 0x41); // K_A
        assert.isTrue(compStoreMatch(builder, DwSystemID.TSS_HOTKEY, '&hotkey', '"[K_A]"'));
        assert.equal(builder['model'].cxStoreArray, 1);
        assert.equal(builder['model'].storeNames.get('&hotkey'), 0);
      });
      it("can handle a HOTKEY store (empty string)", () => {
        tokenBuffer   = stringToTokenBuffer('store(&hotkey) ""');
        const parser  = new Parser(tokenBuffer);
        root          = parser.parse();
        const builder = new KmxBuilder(root);
        builder['buildStores']();
        assert.equal(builder['model'].dwHotKey, 0x0);
        assert.isTrue(compStoreMatch(builder, DwSystemID.TSS_HOTKEY, '&hotkey', '""'));
        assert.equal(builder['model'].cxStoreArray, 1);
        assert.equal(builder['model'].storeNames.get('&hotkey'), 0)
      });
      it("can handle a HOTKEY store (no value)", () => {
        tokenBuffer   = stringToTokenBuffer('store(&hotkey)');
        const parser  = new Parser(tokenBuffer);
        root          = parser.parse();
        const builder = new KmxBuilder(root);
        builder['buildStores']();
        assert.equal(builder['model'].dwHotKey, 0x0);
        assert.isTrue(compStoreMatch(builder, DwSystemID.TSS_HOTKEY, '&hotkey', ''));
        assert.equal(builder['model'].cxStoreArray, 1);
        assert.equal(builder['model'].storeNames.get('&hotkey'), 0);
      });
      it("can handle a HOTKEY store (invalid key)", () => {
        tokenBuffer   = stringToTokenBuffer('store(&hotkey) [K_XXX]');
        const parser  = new Parser(tokenBuffer);
        root          = parser.parse();
        const builder = new KmxBuilder(root);
        builder['buildStores']();
        assert.equal(builder['model'].dwHotKey, 0x0);
        assert.isTrue(compStoreMatch(builder, DwSystemID.TSS_HOTKEY, '&hotkey', '[K_XXX]'));
        assert.equal(builder['model'].cxStoreArray, 1);
        assert.equal(builder['model'].storeNames.get('&hotkey'), 0);
      });
    });
    describe("KmxBuilder.buildGroups", () => {
      beforeEach(() => {
        root = new ASTNode();
      });
      it("can handle a single empty group", () => {
        tokenBuffer   = stringToTokenBuffer('group(one)');
        const parser  = new Parser(tokenBuffer);
        root          = parser.parse();
        const builder = new KmxBuilder(root);
        builder['buildGroups']();
        assert.isTrue(compGroupMatch(builder, 'one', [], '', '', 0, 0x0));
        assert.equal(builder['model'].cxGroupArray, 1);
        assert.equal(builder['model'].groupNames.get('one'), 0);
      });
      it("can handle a single empty group (using keys)", () => {
        tokenBuffer   = stringToTokenBuffer('group(one) using keys');
        const parser  = new Parser(tokenBuffer);
        root          = parser.parse();
        const builder = new KmxBuilder(root);
        builder['buildGroups']();
        assert.isTrue(compGroupMatch(builder, 'one', [], '', '', 0, 0x1));
        assert.equal(builder['model'].cxGroupArray, 1);
        assert.equal(builder['model'].groupNames.get('one'), 0);
      });
      it("can handle three empty groups", () => {
        tokenBuffer   = stringToTokenBuffer('group(one)\ngroup(two)\ngroup(three)');
        const parser  = new Parser(tokenBuffer);
        root          = parser.parse();
        const builder = new KmxBuilder(root);
        builder['buildGroups']();
        assert.isTrue(compGroupMatch(builder, 'one',   [], '', '', 0, 0x0));
        assert.isTrue(compGroupMatch(builder, 'two',   [], '', '', 0, 0x0));
        assert.isTrue(compGroupMatch(builder, 'three', [], '', '', 0, 0x0));
        assert.equal(builder['model'].cxGroupArray, 3);
        assert.equal(builder['model'].groupNames.get('one'),   0);
        assert.equal(builder['model'].groupNames.get('two'),   1);
        assert.equal(builder['model'].groupNames.get('three'), 2);
      });
    });
    describe("KmxBuilder.buildBegins", () => {
      beforeEach(() => {
        root = new ASTNode();
      });
      it("can handle a Unicode begin (debug)", () => {
        tokenBuffer   = stringToTokenBuffer('begin unicode > use(one)\ngroup(one)');
        const parser  = new Parser(tokenBuffer);
        root          = parser.parse();
        const builder = new KmxBuilder(root);
        builder.build(true);
        assert.equal(builder['model'].groupNames.get('one'),   0);
        assert.equal(builder['model'].startGroup_Unicode, 0);
        assert.isTrue(compStoreMatch(builder, DwSystemID.TSS_DEBUG_LINE, 'BUnicode', '1'));
        assert.isTrue(compStoreMatch(builder, DwSystemID.TSS_DEBUG_LINE, 'G0 one', '2'));
      });
      it("can handle a newcontext begin (debug)", () => {
        tokenBuffer   = stringToTokenBuffer('begin newcontext > use(one)\ngroup(one)');
        const parser  = new Parser(tokenBuffer);
        root          = parser.parse();
        const builder = new KmxBuilder(root);
        builder.build(true);
        assert.equal(builder['model'].groupNames.get('one'),   0);
        assert.isTrue(compStoreMatch(builder, DwSystemID.TSS_BEGIN_NEWCONTEXT, '', '0'));
        assert.isTrue(compStoreMatch(builder, DwSystemID.TSS_DEBUG_LINE, 'G0 one', '2'));
      });
      it("can handle a postkeystroke begin (debug)", () => {
        tokenBuffer   = stringToTokenBuffer('begin postkeystroke > use(one)\ngroup(one)');
        const parser  = new Parser(tokenBuffer);
        root          = parser.parse();
        const builder = new KmxBuilder(root);
        builder.build(true);
        assert.equal(builder['model'].groupNames.get('one'),   0);
        assert.isTrue(compStoreMatch(builder, DwSystemID.TSS_BEGIN_POSTKEYSTROKE, '', '0'));
        assert.isTrue(compStoreMatch(builder, DwSystemID.TSS_DEBUG_LINE, 'G0 one', '2'));
      });
      it("can handle an ANSI begin (debug)", () => {
        tokenBuffer   = stringToTokenBuffer('begin ansi > use(one)\ngroup(one)');
        const parser  = new Parser(tokenBuffer);
        root          = parser.parse();
        const builder = new KmxBuilder(root);
        builder.build(true);
        assert.equal(builder['model'].groupNames.get('one'),   0);
        assert.equal(builder['model'].startGroup_ANSI, 0);
        assert.isTrue(compStoreMatch(builder, DwSystemID.TSS_DEBUG_LINE, 'BANSI', '1'));
        assert.isTrue(compStoreMatch(builder, DwSystemID.TSS_DEBUG_LINE, 'G0 one', '2'));
      });
    });
    it("can provide in-memory model for baseline keyboards", function() {
      if (!existsSync(PATH_TO_BASELINE)) {
        this.skip();
      }
      baselineKeyboardNames().forEach((name) => {
        const buffer  = readFile(`${PATH_TO_BASELINE}${name}.kmn`);
        tokenBuffer   = stringToTokenBuffer(buffer);
        const parser  = new Parser(tokenBuffer);
        root          = parser.parse();
        const builder = new KmxBuilder(root);
        const model   = builder.build()
        assert.isNotNull(model, `${name}.kmn`);
      });
    });
  });
});
describe("KmxModel Tests", () => {
  describe("KmxModel", () => {
    beforeEach(() => {
      root   = new ASTNode();
      stores = new ASTNode(NodeType.STORES)
      root.addChild(stores);
    });
    it("has correct values for deprecated header variables", () => {
      const builder = new KmxBuilder(root);
      const model   = builder.build();
      assert.equal(model.dwCheckSum,      0x0);
      assert.equal(model.keyboardID,      0x0);
      assert.equal(model.isRegistered,    0x1);
      assert.equal(model.version,         0x0);
      assert.equal(model.startGroup_ANSI, 0xFFFFFFFF);
    });
  });
});

function compStoreMatch(builder: KmxBuilder, dwSystemID: DwSystemID, dpName: string, dpString: string): boolean {
  return builder['model'].compStores.some((cs: CompStore) => (
    cs.dwSystemID                                  === dwSystemID &&
    builder['model'].compStoreStrings[cs.dpName]   === dpName &&
    builder['model'].compStoreStrings[cs.dpString] === dpString
  ));
}

function compGroupMatch(
  builder:    KmxBuilder,
  dpName:     string,
  dpKeyArray: CompKey[],
  dpMatch:    string,
  dpNoMatch:  string,
  cxKeyArray: number,
  fUsingKeys: number
): boolean {
  return builder['model'].compGroups.some((cg: CompGroup) => (
    builder['model'].compGroupStrings[cg.dpName]    === dpName &&
    cg.dpKeyArray.length                            === dpKeyArray.length &&
    builder['model'].compGroupStrings[cg.dpMatch]   === dpMatch &&
    builder['model'].compGroupStrings[cg.dpNoMatch] === dpNoMatch &&
    cg.cxKeyArray                                   === cxKeyArray &&
    cg.fUsingKeys                                   === fUsingKeys
  ));
}
