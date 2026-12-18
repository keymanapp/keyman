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
import { CompGroup, CompStore, KmxBuilder } from '../../src/ng-compiler/kmx-builder.js';
import { existsSync, readFileSync } from 'node:fs';
import { baselineKeyboardNames, PATH_TO_BASELINE} from './keyboard-names.js';
import { readFile } from './token-buffer.tests.js';
import { TokenBuffer } from '../../src/ng-compiler/token-buffer.js';
import { Parser } from '../../src/ng-compiler/kmn-analyzer.js';
import { DwFileVersion, DwFlags, DwSystemID, ShiftFlags, U_CODE_BEEP, U_CODE_SENTINEL } from '../../src/ng-compiler/kmx-constants.js';
import { stringToTokenBuffer } from '../../src/ng-compiler/token-buffer.js';
import { NodeType } from '../../src/ng-compiler/node-type.js';
import { KmxFileWriter } from '../../src/ng-compiler/kmx-file-writer.js';
import { Token } from '../../src/ng-compiler/lexer.js';
import { TokenType } from '../../src/ng-compiler/token-type.js';
import { VirtualKeyRule } from '../../src/ng-compiler/kmn-analyzer.js';

let   tokenBuffer: TokenBuffer = null;
let   root: ASTNode            = null;
let   stores: ASTNode          = null;
let   builder: KmxBuilder      = null;
let   tmpNode: ASTNode         = null;
let   rhsNode: ASTNode         = null;
const virtualKeyRule           = new VirtualKeyRule();

describe("KmxBuilder Tests", () => {
  describe("KmxBuilder", () => {
    it("can construct a KmxBuilder", () => {
      root = new ASTNode();
      builder = new KmxBuilder(root);
      assert.isNotNull(builder);
    });
    describe("KmxBuilder.build", () => {
      beforeEach(() => {
        root   = new ASTNode();
        stores = new ASTNode(NodeType.STORES)
        root.addChild(stores);
      });
      it("always adds required demprecated COMP_STOREs", () => {
        builder = new KmxBuilder(root);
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
      it("can handle no caps locks stores", () => {
        builder = stringToKmxBuilder('');
        builder['buildStores']();
        assert.equal(builder['model'].dwFlags, 0x0);
        assert.equal(builder['model'].cxStoreArray, 0);
      });
      it("can handle a CAPSALWAYSOFF store", () => {
        builder = stringToKmxBuilder('store(&capsalwaysoff) "1"');
        builder['buildStores']();
        assert.equal(builder['model'].dwFlags, DwFlags.KF_CAPSALWAYSOFF);
        assert.isTrue(compStoreMatch(builder, DwSystemID.TSS_CAPSALWAYSOFF, '&capsalwaysoff', '1'));
        assert.equal(builder['model'].cxStoreArray, 1);
        assert.equal(builder['model'].storeNames.get('&capsalwaysoff'), 0);
      });
      it("can handle a CAPSALWAYSOFF store (invalid value)", () => {
        builder = stringToKmxBuilder('store(&capsalwaysoff) "2"');
        builder['buildStores']();
        assert.equal(builder['model'].dwFlags, 0x0);
        assert.isTrue(compStoreMatch(builder, DwSystemID.TSS_CAPSALWAYSOFF, '&capsalwaysoff', '2'));
        assert.equal(builder['model'].cxStoreArray, 1);
        assert.equal(builder['model'].storeNames.get('&capsalwaysoff'), 0);
      });
      it("can handle a CAPSALWAYSOFF store (no value)", () => {
        builder = stringToKmxBuilder('store(&capsalwaysoff)');
        builder['buildStores']();
        assert.equal(builder['model'].dwFlags, 0x0);
        assert.isTrue(compStoreMatch(builder, DwSystemID.TSS_CAPSALWAYSOFF, '&capsalwaysoff', ''));
        assert.equal(builder['model'].cxStoreArray, 1);
        assert.equal(builder['model'].storeNames.get('&capsalwaysoff'), 0);
      });
      it("can handle a CAPSONONLY store", () => {
        builder = stringToKmxBuilder('store(&capsononly) "1"');
        builder['buildStores']();
        assert.equal(builder['model'].dwFlags, DwFlags.KF_CAPSONONLY);
        assert.isTrue(compStoreMatch(builder, DwSystemID.TSS_CAPSONONLY, '&capsononly', '1'));
        assert.equal(builder['model'].cxStoreArray, 1);
        assert.equal(builder['model'].storeNames.get('&capsononly'), 0);
      });
      it("can handle a CAPSONONLY store (invalid value)", () => {
        builder = stringToKmxBuilder('store(&capsononly) "2"');
        builder['buildStores']();
        assert.equal(builder['model'].dwFlags, 0x0);
        assert.isTrue(compStoreMatch(builder, DwSystemID.TSS_CAPSONONLY, '&capsononly', '2'));
        assert.equal(builder['model'].cxStoreArray, 1);
        assert.equal(builder['model'].storeNames.get('&capsononly'), 0);
      });
      it("can handle a CAPSONONLY store (no value)", () => {
        builder = stringToKmxBuilder('store(&capsononly)');
        builder['buildStores']();
        assert.equal(builder['model'].dwFlags, 0x0);
        assert.isTrue(compStoreMatch(builder, DwSystemID.TSS_CAPSONONLY, '&capsononly', ''));
        assert.equal(builder['model'].cxStoreArray, 1);
        assert.equal(builder['model'].storeNames.get('&capsononly'), 0);
      });
      it("can handle a HOTKEY store (keycode)", () => {
        builder = stringToKmxBuilder('store(&hotkey) [K_A]');
        builder['buildStores']();
        assert.equal(builder['model'].dwHotKey, 0x41);
        assert.isTrue(compStoreMatch(builder, DwSystemID.TSS_HOTKEY, '&hotkey', String(0x41)));
        assert.equal(builder['model'].cxStoreArray, 1);
        assert.equal(builder['model'].storeNames.get('&hotkey'), 0);
      });
      it("can handle a HOTKEY store (ALT and keycode)", () => {
        builder = stringToKmxBuilder('store(&hotkey) [ALT K_A]');
        builder['buildStores']();
        assert.equal(builder['model'].dwHotKey, 0x10041); // K_A|DwHotKey.HK_ALT
        assert.isTrue(compStoreMatch(builder, DwSystemID.TSS_HOTKEY, '&hotkey', String(0x10041)));
        assert.equal(builder['model'].cxStoreArray, 1);
        assert.equal(builder['model'].storeNames.get('&hotkey'), 0)
      });
      it("can handle a HOTKEY store (CTRL and keycode)", () => {
        builder = stringToKmxBuilder('store(&hotkey) [CTRL K_A]');
        builder['buildStores']();
        assert.equal(builder['model'].dwHotKey, 0x20041); // K_A|DwHotKey.HK_CTRL
        assert.isTrue(compStoreMatch(builder, DwSystemID.TSS_HOTKEY, '&hotkey', String(0x20041)));
        assert.equal(builder['model'].cxStoreArray, 1);
        assert.equal(builder['model'].storeNames.get('&hotkey'), 0);
      });
      it("can handle a HOTKEY store (SHIFT and keycode)", () => {
        builder = stringToKmxBuilder('store(&hotkey) [SHIFT K_A]');
        builder['buildStores']();
        assert.equal(builder['model'].dwHotKey, 0x40041); // K_A|DwHotKey.HK_SHIFT
        assert.isTrue(compStoreMatch(builder, DwSystemID.TSS_HOTKEY, '&hotkey', String(0x40041)));
        assert.equal(builder['model'].cxStoreArray, 1);
        assert.equal(builder['model'].storeNames.get('&hotkey'), 0);
      });
      it("can handle a HOTKEY store (string wrapped virtual key)", () => {
        builder = stringToKmxBuilder('store(&hotkey) "[K_A]"');
        builder['buildStores']();
        assert.equal(builder['model'].dwHotKey, 0x41); // K_A
        assert.isTrue(compStoreMatch(builder, DwSystemID.TSS_HOTKEY, '&hotkey', String(0x41)));
        assert.equal(builder['model'].cxStoreArray, 1);
        assert.equal(builder['model'].storeNames.get('&hotkey'), 0);
      });
      it("can handle a HOTKEY store (empty string)", () => {
        builder = stringToKmxBuilder('store(&hotkey) ""');
        builder['buildStores']();
        assert.equal(builder['model'].dwHotKey, 0x0);
        assert.isTrue(compStoreMatch(builder, DwSystemID.TSS_HOTKEY, '&hotkey', String(0x0)));
        assert.equal(builder['model'].cxStoreArray, 1);
        assert.equal(builder['model'].storeNames.get('&hotkey'), 0)
      });
      it("can handle a HOTKEY store (no value)", () => {
        builder = stringToKmxBuilder('store(&hotkey)');
        builder['buildStores']();
        assert.equal(builder['model'].dwHotKey, 0x0);
        assert.isTrue(compStoreMatch(builder, DwSystemID.TSS_HOTKEY, '&hotkey', String(0x0)));
        assert.equal(builder['model'].cxStoreArray, 1);
        assert.equal(builder['model'].storeNames.get('&hotkey'), 0);
      });
      it("can handle a HOTKEY store (invalid key)", () => {
        builder = stringToKmxBuilder('store(&hotkey) [K_XXX]');
        builder['buildStores']();
        assert.equal(builder['model'].dwHotKey, 0x0);
        assert.isTrue(compStoreMatch(builder, DwSystemID.TSS_HOTKEY, '&hotkey', String(0x0)));
        assert.equal(builder['model'].cxStoreArray, 1);
        assert.equal(builder['model'].storeNames.get('&hotkey'), 0);
      });
      it("can handle a NAME store", () => {
        builder = stringToKmxBuilder('store(&name) \'my keyboard\'');
        builder['buildStores']();
        assert.isTrue(compStoreMatch(builder, DwSystemID.TSS_NAME, '&name', "my keyboard"));
        assert.equal(builder['model'].cxStoreArray, 1);
        assert.equal(builder['model'].storeNames.get('&name'), 0);
      });
      it("can handle a SHIFTFREESCAPS store", () => {
        builder = stringToKmxBuilder('store(&shiftfreescaps) "1"');
        builder['buildStores']();
        assert.equal(builder['model'].dwFlags, DwFlags.KF_SHIFTFREESCAPS);
        assert.isTrue(compStoreMatch(builder, DwSystemID.TSS_SHIFTFREESCAPS, '&shiftfreescaps', '1'));
        assert.equal(builder['model'].cxStoreArray, 1);
        assert.equal(builder['model'].storeNames.get('&shiftfreescaps'), 0);
      });
      it("can handle a SHIFTFREESCAPS store (invalid value)", () => {
        builder = stringToKmxBuilder('store(&shiftfreescaps) "2"');
        builder['buildStores']();
        assert.equal(builder['model'].dwFlags, 0x0);
        assert.isTrue(compStoreMatch(builder, DwSystemID.TSS_SHIFTFREESCAPS, '&shiftfreescaps', '2'));
        assert.equal(builder['model'].cxStoreArray, 1);
        assert.equal(builder['model'].storeNames.get('&shiftfreescaps'), 0);
      });
      it("can handle a SHIFTFREESCAPS store (no value)", () => {
        builder = stringToKmxBuilder('store(&shiftfreescaps)');
        builder['buildStores']();
        assert.equal(builder['model'].dwFlags, 0x0);
        assert.isTrue(compStoreMatch(builder, DwSystemID.TSS_SHIFTFREESCAPS, '&shiftfreescaps', ''));
        assert.equal(builder['model'].cxStoreArray, 1);
        assert.equal(builder['model'].storeNames.get('&shiftfreescaps'), 0);
      });
      it("can handle a VERSION store", () => {
        builder = stringToKmxBuilder('store(&version) \'6.0\'');
        builder['buildStores']();
        assert.equal(builder['model'].dwFileVersion, DwFileVersion.VERSION_60);
        assert.isTrue(compStoreMatch(builder, DwSystemID.TSS_VERSION, '&version', "6.0"));
        assert.equal(builder['model'].cxStoreArray, 1);
        assert.equal(builder['model'].storeNames.get('&version'), 0);
      });
    });
    describe("KmxBuilder.buildGroups", () => {
      beforeEach(() => {
        root = new ASTNode();
      });
      it("can handle a single empty group", () => {
        builder = stringToKmxBuilder('group(one)');
        builder['buildGroups']();
        assert.isTrue(compGroupMatch(builder, 'one', 0, '', '', 0, 0x0));
        assert.equal(builder['model'].cxGroupArray, 1);
        assert.equal(builder['model'].groupNames.get('one'), 0);
      });
      it("can handle a single empty group (using keys)", () => {
        builder = stringToKmxBuilder('group(one) using keys');
        builder['buildGroups']();
        assert.isTrue(compGroupMatch(builder, 'one', 0, '', '', 0, 0x1));
        assert.equal(builder['model'].cxGroupArray, 1);
        assert.equal(builder['model'].groupNames.get('one'), 0);
      });
      it("can handle three empty groups", () => {
        builder = stringToKmxBuilder('group(one)\ngroup(two)\ngroup(three)');
        builder['buildGroups']();
        assert.isTrue(compGroupMatch(builder, 'one',   0, '', '', 0, 0x0));
        assert.isTrue(compGroupMatch(builder, 'two',   0, '', '', 0, 0x0));
        assert.isTrue(compGroupMatch(builder, 'three', 0, '', '', 0, 0x0));
        assert.equal(builder['model'].cxGroupArray, 3);
        assert.equal(builder['model'].groupNames.get('one'),   0);
        assert.equal(builder['model'].groupNames.get('two'),   1);
        assert.equal(builder['model'].groupNames.get('three'), 2);
      });
    });
    describe("KmxBuilder.processRhsNode", () => {
      beforeEach(() => {
        rhsNode = new ASTNode(NodeType.RHS);
        builder = stringToKmxBuilder('');
      });
      it("can handle a single string", () => {
        rhsNode.addNewChildWithToken(NodeType.STRING, new Token(TokenType.STRING, 'abc'));
        const dpOutput = builder['processRhsNode'](rhsNode);
        assert.deepEqual(dpOutput, 'abc');
      });
      it("can handle a single beep", () => {
        rhsNode.addNewChildWithToken(NodeType.BEEP, new Token(TokenType.BEEP, 'beep'));
        const dpOutput = builder['processRhsNode'](rhsNode);
        assert.deepEqual(dpOutput, `${U_CODE_SENTINEL}${U_CODE_BEEP}`);
      });
    });
    describe("KmxBuilder.processVirtualKey", () => {
      beforeEach(() => {
        tmpNode = new ASTNode();
        builder = stringToKmxBuilder('');
      });
      it("can handle a simple virtual key", () => {
        tokenBuffer             = stringToTokenBuffer('[K_N]');
        virtualKeyRule.parse(tokenBuffer, tmpNode);
        const virtualKeyNode    = tmpNode.getSoleChild();
        const [key, shiftFlags] = builder['processVirtualKey'](virtualKeyNode);
        assert.equal(key, 0x4E);
        assert.equal(shiftFlags, ShiftFlags.ISVIRTUALKEY);
      });
      it("can handle a LCTRL virtual key", () => {
        tokenBuffer             = stringToTokenBuffer('[LCTRL K_N]');
        virtualKeyRule.parse(tokenBuffer, tmpNode);
        const virtualKeyNode    = tmpNode.getSoleChild();
        const [key, shiftFlags] = builder['processVirtualKey'](virtualKeyNode);
        assert.equal(key, 0x4E);
        assert.equal(shiftFlags, ShiftFlags.ISVIRTUALKEY|ShiftFlags.LCTRLFLAG);
      });
      it("can handle a CTRL virtual key", () => {
        tokenBuffer             = stringToTokenBuffer('[CTRL K_N]');
        virtualKeyRule.parse(tokenBuffer, tmpNode);
        const virtualKeyNode    = tmpNode.getSoleChild();
        const [key, shiftFlags] = builder['processVirtualKey'](virtualKeyNode);
        assert.equal(key, 0x4E);
        assert.equal(shiftFlags, ShiftFlags.ISVIRTUALKEY|ShiftFlags.K_CTRLFLAG);
      });
      it("can handle a LALT virtual key", () => {
        tokenBuffer             = stringToTokenBuffer('[LALT K_N]');
        virtualKeyRule.parse(tokenBuffer, tmpNode);
        const virtualKeyNode    = tmpNode.getSoleChild();
        const [key, shiftFlags] = builder['processVirtualKey'](virtualKeyNode);
        assert.equal(key, 0x4E);
        assert.equal(shiftFlags, ShiftFlags.ISVIRTUALKEY|ShiftFlags.LALTFLAG);
      });
      it("can handle a ALT virtual key", () => {
        tokenBuffer             = stringToTokenBuffer('[ALT K_N]');
        virtualKeyRule.parse(tokenBuffer, tmpNode);
        const virtualKeyNode    = tmpNode.getSoleChild();
        const [key, shiftFlags] = builder['processVirtualKey'](virtualKeyNode);
        assert.equal(key, 0x4E);
        assert.equal(shiftFlags, ShiftFlags.ISVIRTUALKEY|ShiftFlags.K_ALTFLAG);
      });
      it("can handle a two-modifier virtual key", () => {
        tokenBuffer             = stringToTokenBuffer('[SHIFT CTRL K_N]');
        virtualKeyRule.parse(tokenBuffer, tmpNode);
        const virtualKeyNode    = tmpNode.getSoleChild();
        const [key, shiftFlags] = builder['processVirtualKey'](virtualKeyNode);
        assert.equal(key, 0x4E);
        assert.equal(shiftFlags, ShiftFlags.ISVIRTUALKEY|ShiftFlags.K_SHIFTFLAG|ShiftFlags.K_CTRLFLAG);
      });
    });
    describe("KmxBuilder.buildBegins", () => {
      beforeEach(() => {
        root = new ASTNode();
      });
      it("can handle a Unicode begin (debug)", () => {
        builder = stringToKmxBuilder('begin unicode > use(one)\ngroup(one)');
        builder.build(true);
        assert.equal(builder['model'].groupNames.get('one'),   0);
        assert.equal(builder['model'].startGroup_Unicode, 0);
        assert.isTrue(compStoreMatch(builder, DwSystemID.TSS_DEBUG_LINE, 'BUnicode', '1'));
        assert.isTrue(compStoreMatch(builder, DwSystemID.TSS_DEBUG_LINE, 'G0 one', '2'));
      });
      it("can handle a newcontext begin (debug)", () => {
        builder = stringToKmxBuilder('begin newcontext > use(one)\ngroup(one)');
        builder.build(true);
        assert.equal(builder['model'].groupNames.get('one'),   0);
        assert.isTrue(compStoreMatch(builder, DwSystemID.TSS_BEGIN_NEWCONTEXT, '', '0'));
        assert.isTrue(compStoreMatch(builder, DwSystemID.TSS_DEBUG_LINE, 'G0 one', '2'));
      });
      it("can handle a postkeystroke begin (debug)", () => {
        builder = stringToKmxBuilder('begin postkeystroke > use(one)\ngroup(one)');
        builder.build(true);
        assert.equal(builder['model'].groupNames.get('one'),   0);
        assert.isTrue(compStoreMatch(builder, DwSystemID.TSS_BEGIN_POSTKEYSTROKE, '', '0'));
        assert.isTrue(compStoreMatch(builder, DwSystemID.TSS_DEBUG_LINE, 'G0 one', '2'));
      });
      it("can handle an ANSI begin (debug)", () => {
        builder = stringToKmxBuilder('begin ansi > use(one)\ngroup(one)');
        builder.build(true);
        assert.equal(builder['model'].groupNames.get('one'),   0);
        assert.equal(builder['model'].startGroup_ANSI, 0);
        assert.isTrue(compStoreMatch(builder, DwSystemID.TSS_DEBUG_LINE, 'BANSI', '1'));
        assert.isTrue(compStoreMatch(builder, DwSystemID.TSS_DEBUG_LINE, 'G0 one', '2'));
      });
      it("can handle a default ANSI begin (debug)", () => {
        builder = stringToKmxBuilder('begin > use(one)\ngroup(one)');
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
        builder       = new KmxBuilder(root);
        const model   = builder.build()
        assert.isNotNull(model, `${name}.kmn`);
      });
    });
    it("can compile baseline keyboards", function() {
      if (!existsSync(PATH_TO_BASELINE)) {
        this.skip();
      }
      baselineKeyboardNames().slice(0,12).forEach((name) => {
        const buffer  = readFile(`${PATH_TO_BASELINE}${name}.kmn`);
        tokenBuffer   = stringToTokenBuffer(buffer);
        const parser  = new Parser(tokenBuffer);
        root          = parser.parse();
        builder       = new KmxBuilder(root);
        const model   = builder.build()
        const writer  = new KmxFileWriter();
        const file    = writer.write(model);
        const kmx     = readFileSync(`${PATH_TO_BASELINE}${name}.kmx`);
        const cppCopy = Uint8Array.from(kmx);
        cppCopy.fill(0, 8, 12);
        const tsCopy = Uint8Array.from(file);
        tsCopy.fill(0, 8, 12);
        const differences: number[] = [];
        for (let i = 0; i < kmx.length; i++) {
          if (kmx[i] !== file[i] && (i < 8 || i >= 12)) {
            differences.push(i);
          }
        }
        assert.deepEqual(differences, []);
        assert.isTrue(kmx.equals(file));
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
      builder     = new KmxBuilder(root);
      const model = builder.build();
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
  dpKeyArray: number,
  dpMatch:    string,
  dpNoMatch:  string,
  cxKeyArray: number,
  fUsingKeys: number
): boolean {
  return builder['model'].compGroups.some((cg: CompGroup) => (
    builder['model'].compGroupStrings[cg.dpName]                                === dpName &&
    cg.dpKeyArray                                                               === dpKeyArray &&
    (cg.dpMatch   === 0 ? '' : builder['model'].compGroupStrings[cg.dpMatch])   === dpMatch &&
    (cg.dpNoMatch === 0 ? '' : builder['model'].compGroupStrings[cg.dpNoMatch]) === dpNoMatch &&
    cg.cxKeyArray                                                               === cxKeyArray &&
    cg.fUsingKeys                                                               === fUsingKeys
  ));
}

export function stringToKmxBuilder(buffer: string): KmxBuilder {
  const tokenBuffer = stringToTokenBuffer(buffer);
  const parser      = new Parser(tokenBuffer);
  root              = parser.parse();
  return new KmxBuilder(root);
}

