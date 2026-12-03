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
import { CompStore, KmxBuilder } from '../../src/ng-compiler/kmx-builder.js';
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
        assert.isTrue(builder['model'].compStore.some(
          (cs: CompStore) => (cs.dwSystemID == DwSystemID.TSS_CUSTOMKEYMANEDITION && cs.dpString == '0')));
        assert.isTrue(builder['model'].compStore.some(
          (cs: CompStore) => (cs.dwSystemID == DwSystemID.TSS_CUSTOMKEYMANEDITIONNAME && cs.dpString == 'Keyman')));
      });
    });
    describe("KmxBuilder.buildStores", () => {
      beforeEach(() => {
        root = new ASTNode();
      });
      it("can handle a VERSION store", () => {
        tokenBuffer   = stringToTokenBuffer('store(&version) \'6.0\'');
        const parser  = new Parser(tokenBuffer);
        root          = parser.parse();
        const builder = new KmxBuilder(root);
        builder['buildStores']();
        assert.equal(builder['model'].dwFileVersion, DwFileVersion.VERSION_60);
        assert.isTrue(builder['model'].compStore.some(
          (cs: CompStore) => (cs.dwSystemID === DwSystemID.TSS_VERSION && cs.dpString === "'6.0'" && cs.dpName === '&version')));
        assert.equal(builder['model'].cxStoreArray, 1);
        assert.equal(builder['model'].storeNames.get('&version'), 0)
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
        assert.isTrue(builder['model'].compStore.some(
          (cs: CompStore) => (cs.dwSystemID === DwSystemID.TSS_SHIFTFREESCAPS && cs.dpString === '"1"' && cs.dpName === '&shiftfreescaps')));
        assert.equal(builder['model'].cxStoreArray, 1);
        assert.equal(builder['model'].storeNames.get('&shiftfreescaps'), 0)
      });
      it("can handle a SHIFTFREESCAPS store (invalid value)", () => {
        tokenBuffer   = stringToTokenBuffer('store(&shiftfreescaps) "2"');
        const parser  = new Parser(tokenBuffer);
        root          = parser.parse();
        const builder = new KmxBuilder(root);
        builder['buildStores']();
        assert.equal(builder['model'].dwFlags, 0x0);
        assert.isTrue(builder['model'].compStore.some(
          (cs: CompStore) => (cs.dwSystemID === DwSystemID.TSS_SHIFTFREESCAPS && cs.dpString === '"2"' && cs.dpName === '&shiftfreescaps')));
        assert.equal(builder['model'].cxStoreArray, 1);
        assert.equal(builder['model'].storeNames.get('&shiftfreescaps'), 0)
      });
      it("can handle a SHIFTFREESCAPS store (no value)", () => {
        tokenBuffer   = stringToTokenBuffer('store(&shiftfreescaps)');
        const parser  = new Parser(tokenBuffer);
        root          = parser.parse();
        const builder = new KmxBuilder(root);
        builder['buildStores']();
        assert.equal(builder['model'].dwFlags, 0x0);
        assert.isTrue(builder['model'].compStore.some(
          (cs: CompStore) => (cs.dwSystemID === DwSystemID.TSS_SHIFTFREESCAPS && cs.dpString === '' && cs.dpName === '&shiftfreescaps')));
        assert.equal(builder['model'].cxStoreArray, 1);
        assert.equal(builder['model'].storeNames.get('&shiftfreescaps'), 0)
      });
      it("can handle a CAPSONONLY store", () => {
        tokenBuffer   = stringToTokenBuffer('store(&capsononly) "1"');
        const parser  = new Parser(tokenBuffer);
        root          = parser.parse();
        const builder = new KmxBuilder(root);
        builder['buildStores']();
        assert.equal(builder['model'].dwFlags, DwFlags.KF_CAPSONONLY);
        assert.isTrue(builder['model'].compStore.some(
          (cs: CompStore) => (cs.dwSystemID === DwSystemID.TSS_CAPSONONLY && cs.dpString === '"1"' && cs.dpName === '&capsononly')));
        assert.equal(builder['model'].cxStoreArray, 1);
        assert.equal(builder['model'].storeNames.get('&capsononly'), 0)
      });
      it("can handle a CAPSONONLY store (invalid value)", () => {
        tokenBuffer   = stringToTokenBuffer('store(&capsononly) "2"');
        const parser  = new Parser(tokenBuffer);
        root          = parser.parse();
        const builder = new KmxBuilder(root);
        builder['buildStores']();
        assert.equal(builder['model'].dwFlags, 0x0);
        assert.isTrue(builder['model'].compStore.some(
          (cs: CompStore) => (cs.dwSystemID === DwSystemID.TSS_CAPSONONLY && cs.dpString === '"2"' && cs.dpName === '&capsononly')));
        assert.equal(builder['model'].cxStoreArray, 1);
        assert.equal(builder['model'].storeNames.get('&capsononly'), 0)
      });
      it("can handle a CAPSONONLY store (no value)", () => {
        tokenBuffer   = stringToTokenBuffer('store(&capsononly)');
        const parser  = new Parser(tokenBuffer);
        root          = parser.parse();
        const builder = new KmxBuilder(root);
        builder['buildStores']();
        assert.equal(builder['model'].dwFlags, 0x0);
        assert.isTrue(builder['model'].compStore.some(
          (cs: CompStore) => (cs.dwSystemID === DwSystemID.TSS_CAPSONONLY && cs.dpString === '' && cs.dpName === '&capsononly')));
        assert.equal(builder['model'].cxStoreArray, 1);
        assert.equal(builder['model'].storeNames.get('&capsononly'), 0)
      });
      it("can handle a CAPSALWAYSOFF store", () => {
        tokenBuffer   = stringToTokenBuffer('store(&capsalwaysoff) "1"');
        const parser  = new Parser(tokenBuffer);
        root          = parser.parse();
        const builder = new KmxBuilder(root);
        builder['buildStores']();
        assert.equal(builder['model'].dwFlags, DwFlags.KF_CAPSALWAYSOFF);
        assert.isTrue(builder['model'].compStore.some(
          (cs: CompStore) => (cs.dwSystemID === DwSystemID.TSS_CAPSALWAYSOFF && cs.dpString === '"1"' && cs.dpName === '&capsalwaysoff')));
        assert.equal(builder['model'].cxStoreArray, 1);
        assert.equal(builder['model'].storeNames.get('&capsalwaysoff'), 0)
      });
      it("can handle a CAPSALWAYSOFF store (invalid value)", () => {
        tokenBuffer   = stringToTokenBuffer('store(&capsalwaysoff) "2"');
        const parser  = new Parser(tokenBuffer);
        root          = parser.parse();
        const builder = new KmxBuilder(root);
        builder['buildStores']();
        assert.equal(builder['model'].dwFlags, 0x0);
        assert.isTrue(builder['model'].compStore.some(
          (cs: CompStore) => (cs.dwSystemID === DwSystemID.TSS_CAPSALWAYSOFF && cs.dpString === '"2"' && cs.dpName === '&capsalwaysoff')));
        assert.equal(builder['model'].cxStoreArray, 1);
        assert.equal(builder['model'].storeNames.get('&capsalwaysoff'), 0)
      });
      it("can handle a CAPSALWAYSOFF store (no value)", () => {
        tokenBuffer   = stringToTokenBuffer('store(&capsalwaysoff)');
        const parser  = new Parser(tokenBuffer);
        root          = parser.parse();
        const builder = new KmxBuilder(root);
        builder['buildStores']();
        assert.equal(builder['model'].dwFlags, 0x0);
        assert.isTrue(builder['model'].compStore.some(
          (cs: CompStore) => (cs.dwSystemID === DwSystemID.TSS_CAPSALWAYSOFF && cs.dpString === '' && cs.dpName === '&capsalwaysoff')));
        assert.equal(builder['model'].cxStoreArray, 1);
        assert.equal(builder['model'].storeNames.get('&capsalwaysoff'), 0)
      });
      it("can handle a HOTKEY store (keycode)", () => {
        tokenBuffer   = stringToTokenBuffer('store(&hotkey) [K_A]');
        const parser  = new Parser(tokenBuffer);
        root          = parser.parse();
        const builder = new KmxBuilder(root);
        builder['buildStores']();
        assert.equal(builder['model'].dwHotKey, 0x41);
        assert.isTrue(builder['model'].compStore.some(
          (cs: CompStore) => (cs.dwSystemID === DwSystemID.TSS_HOTKEY && cs.dpString === '[K_A]' && cs.dpName === '&hotkey')));
        assert.equal(builder['model'].cxStoreArray, 1);
        assert.equal(builder['model'].storeNames.get('&hotkey'), 0)
      });
      it("can handle a HOTKEY store (ALT and keycode)", () => {
        tokenBuffer   = stringToTokenBuffer('store(&hotkey) [ALT K_A]');
        const parser  = new Parser(tokenBuffer);
        root          = parser.parse();
        const builder = new KmxBuilder(root);
        builder['buildStores']();
        assert.equal(builder['model'].dwHotKey, 0x10041); // K_A|DwHotKey.HK_ALT
        assert.isTrue(builder['model'].compStore.some(
          (cs: CompStore) => (cs.dwSystemID === DwSystemID.TSS_HOTKEY && cs.dpString === '[ALT K_A]' && cs.dpName === '&hotkey')));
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
        assert.isTrue(builder['model'].compStore.some(
          (cs: CompStore) => (cs.dwSystemID === DwSystemID.TSS_HOTKEY && cs.dpString === '[CTRL K_A]' && cs.dpName === '&hotkey')));
        assert.equal(builder['model'].cxStoreArray, 1);
        assert.equal(builder['model'].storeNames.get('&hotkey'), 0)
      });
      it("can handle a HOTKEY store (SHIFT and keycode)", () => {
        tokenBuffer   = stringToTokenBuffer('store(&hotkey) [SHIFT K_A]');
        const parser  = new Parser(tokenBuffer);
        root          = parser.parse();
        const builder = new KmxBuilder(root);
        builder['buildStores']();
        assert.equal(builder['model'].dwHotKey, 0x40041); // K_A|DwHotKey.HK_SHIFT
        assert.isTrue(builder['model'].compStore.some(
          (cs: CompStore) => (cs.dwSystemID === DwSystemID.TSS_HOTKEY && cs.dpString === '[SHIFT K_A]' && cs.dpName === '&hotkey')));
        assert.equal(builder['model'].cxStoreArray, 1);
        assert.equal(builder['model'].storeNames.get('&hotkey'), 0)
      });
      it("can handle a HOTKEY store (string wrapped virtual key)", () => {
        tokenBuffer   = stringToTokenBuffer('store(&hotkey) "[K_A]"');
        const parser  = new Parser(tokenBuffer);
        root          = parser.parse();
        const builder = new KmxBuilder(root);
        builder['buildStores']();
        assert.equal(builder['model'].dwHotKey, 0x41); // K_A
        assert.isTrue(builder['model'].compStore.some(
          (cs: CompStore) => (cs.dwSystemID === DwSystemID.TSS_HOTKEY && cs.dpString === '"[K_A]"' && cs.dpName === '&hotkey')));
        assert.equal(builder['model'].cxStoreArray, 1);
        assert.equal(builder['model'].storeNames.get('&hotkey'), 0)
      });
      it("can handle a HOTKEY store (empty string)", () => {
        tokenBuffer   = stringToTokenBuffer('store(&hotkey) ""');
        const parser  = new Parser(tokenBuffer);
        root          = parser.parse();
        const builder = new KmxBuilder(root);
        builder['buildStores']();
        assert.equal(builder['model'].dwHotKey, 0x0);
        assert.isTrue(builder['model'].compStore.some(
          (cs: CompStore) => (cs.dwSystemID === DwSystemID.TSS_HOTKEY && cs.dpString === '""' && cs.dpName === '&hotkey')));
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
        assert.isTrue(builder['model'].compStore.some(
          (cs: CompStore) => (cs.dwSystemID === DwSystemID.TSS_HOTKEY && cs.dpString === '' && cs.dpName === '&hotkey')));
        assert.equal(builder['model'].cxStoreArray, 1);
        assert.equal(builder['model'].storeNames.get('&hotkey'), 0)
      });
      it("can handle a HOTKEY store (invalid key)", () => {
        tokenBuffer   = stringToTokenBuffer('store(&hotkey) [K_XXX]');
        const parser  = new Parser(tokenBuffer);
        root          = parser.parse();
        const builder = new KmxBuilder(root);
        builder['buildStores']();
        assert.equal(builder['model'].dwHotKey, 0x0);
        assert.isTrue(builder['model'].compStore.some(
          (cs: CompStore) => (cs.dwSystemID === DwSystemID.TSS_HOTKEY && cs.dpString === '[K_XXX]' && cs.dpName === '&hotkey')));
        assert.equal(builder['model'].cxStoreArray, 1);
        assert.equal(builder['model'].storeNames.get('&hotkey'), 0)
      });
    });
    describe("KmxBuilder.buildGroups", () => {
      beforeEach(() => {
        root = new ASTNode();
      });
      it.skip("can handle a single group", () => {
        tokenBuffer   = stringToTokenBuffer('group(one)');
        const parser  = new Parser(tokenBuffer);
        root          = parser.parse();
        const builder = new KmxBuilder(root);
        builder['buildGroups']();
        assert.equal(builder['model'].cxGroupArray, 1);
        assert.equal(builder['model'].groupNames.get('one'), 0)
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
        assert.isNotNull(builder.build(), `${name}.kmn`);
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
      assert.equal(model.KeyboardID,      0x0);
      assert.equal(model.IsRegistered,    0x1);
      assert.equal(model.version,         0x0);
      assert.equal(model.startGroup_ANSI, 0xFFFFFFFF);
    });
  });
});
