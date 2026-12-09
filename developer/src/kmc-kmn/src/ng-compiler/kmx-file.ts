/*
 * Keyman is copyright (C) SIL Global. MIT License.
 *
 * Created by Dr Mark C. Sinclair on 2026-12-04
 *
 * KMC KMN Next Generation Semantic Model Builder KMX file format (KmxFile)
 */

import * as r from 'restructure';

export const KMX_HEADER_SIZE     = 64;
export const KMX_COMP_STORE_SIZE = 12;
export const KMX_COMP_GROUP_SIZE = 24;
export const KMX_COMP_KEY_SIZE   = 20;

export class KmxFile {
  public readonly KMX_HEADER:             any;
  public readonly KMX_COMP_STORE:         any;
  public readonly KMX_COMP_STORES:        any;
  public readonly KMX_STRING:             any;
  public readonly KMX_COMP_STORE_STRINGS: any;
  public readonly KMX_COMP_GROUP:         any;
  public readonly KMX_COMP_GROUPS:        any;
  public readonly KMX_COMP_GROUP_STRINGS: any;
  public readonly KMX_COMP_KEY:           any;
  public readonly KMX_COMP_KEYS:          any;
  public readonly KMX_COMP_KEY_STRINGS:   any;
  public readonly KMX_FILE:               any;

  constructor() {
    this.KMX_HEADER = new r.Struct({
      dwIdentifier:       r.uint32le,
      dwFileVersion:      r.uint32le,
      dwCheckSum:         r.uint32le,
      keyboardID:         r.uint32le,
      isRegistered:       r.uint32le,
      version:            r.uint32le,
      cxStoreArray:       r.uint32le,
      cxGroupArray:       r.uint32le,
      dpStoreArray:       r.uint32le,
      dpGroupArray:       r.uint32le,
      startGroup_ANSI:    r.uint32le,
      startGroup_Unicode: r.uint32le,
      dwFlags:            r.uint32le,
      dwHotKey:           r.uint32le,
      dpBitmapOffset:     r.uint32le,
      dwBitmapSize:       r.uint32le
    });

    this.KMX_COMP_STORE = new r.Struct({
      dwSystemID: r.uint32le,
      dpName:     r.uint32le,
      dpString:   r.uint32le
    });

    this.KMX_COMP_STORES = new r.Array(this.KMX_COMP_STORE, 'header.cxStoreArray');

    this.KMX_STRING = new r.String(null, 'utf16le');

    this.KMX_COMP_STORE_STRINGS = new r.Array(this.KMX_STRING, 'len');

    this.KMX_COMP_GROUP = new r.Struct({
      dpName:     r.uint32le,
      dpKeyArray: r.uint32le,
      dpMatch:    r.uint32le,
      dpNoMatch:  r.uint32le,
      cxKeyArray: r.uint32le,
      fUsingKeys: r.uint32le
    });

    this.KMX_COMP_GROUPS = new r.Array(this.KMX_COMP_GROUP, 'header.cxGroupArray');

    this.KMX_COMP_GROUP_STRINGS = new r.Array(this.KMX_STRING, 'len');

    this.KMX_COMP_KEY = new r.Struct({
      key:        r.int16le,
      unused:     r.int16le, // reserved
      line:       r.int32le,
      shiftFlags: r.int32le,
      dpOutput:   r.int32le,
      dpContext:  r.int32le
    });

    this.KMX_COMP_KEYS = new r.Array(this.KMX_COMP_KEY, 'len');

    this.KMX_COMP_KEY_STRINGS = new r.Array(this.KMX_STRING, 'len');

    this.KMX_FILE = new r.Struct({
      header:           this.KMX_HEADER,
      compStores:       this.KMX_COMP_STORES,
      compStoreStrings: this.KMX_COMP_STORE_STRINGS,
      compGroups:       this.KMX_COMP_GROUPS,
      compGroupStrings: this.KMX_COMP_GROUP_STRINGS,
      compKeys:         this.KMX_COMP_KEYS,
      compKeyStrings:   this.KMX_COMP_KEY_STRINGS
    });
  }
}
