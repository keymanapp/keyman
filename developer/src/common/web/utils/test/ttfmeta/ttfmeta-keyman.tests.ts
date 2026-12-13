/*
 * Keyman is copyright (C) SIL Global. MIT License.
 *
 * Created by mcdurdin on 2026-12-07
 *
 * Tests that flush out misuse of DataView offsets
 */

import * as fs from 'node:fs';
import { makePathToFixture } from '../helpers/index.js';
import ttfMeta from "../../src/ttfmeta/lib/index.js";
import { assert } from 'chai';

describe('ttfmeta Buffer usage', function() {
  it('should safely read from a Node Buffer', function() {
    // This test failed with Node 26, see #17074
    const fontFile = makePathToFixture('ttfmeta', 'NotoSerifAhom-Regular.ttf');
    const data = fs.readFileSync(fontFile);
    const ttf = ttfMeta.ttfInfoSync(data);
    assert.isObject(ttf);
    assert.equal((<any>ttf.tables.name)[1], 'Noto Serif Ahom');
  });
});