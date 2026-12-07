/*
 * Keyman is copyright (C) SIL Global. MIT License.
 *
 * Created by Dr Mark C. Sinclair on 2026-12-04
 *
 * KMC KMN Next Generation Semantic Model Builder KMX file format (KmxFile)
 */

import * as r from 'restructure';

export interface BUILDER_KMX_HEADER {
  dwIdentifier:       number;
  dwFileVersion:      number;
  dwCheckSum:         number;
  keyboardID:         number;
  isRegistered:       number;
  version:            number;
  cxStoreArray:       number;
  cxGroupArray:       number;
  dpStoreArray:       number;
  dpGroupArray:       number;
  startGroup_ANSI:    number;
  startGroup_Unicode: number;
  dwFlags:            number;
  dwHotKey:           number;
  dpBitmapOffset:     number;
  dwBitmapSize:       number;
}

export interface BUILDER_KMX_COMP_STORE {
  dwSystemID: number;
  dpName:     number;
  dpString:   number;
}

export interface BUILDER_KMX_COMP_GROUP {
  dpName:     number;
  dpKeyArray: number;
  dpMatch:    number;
  dpNoMatch:  number;
  cxKeyArray: number;
  fUsingKeys: number;
}

export interface BUILDER_KMX_FILE {
  header:           BUILDER_KMX_HEADER;
  compStores:       BUILDER_KMX_COMP_STORE[];
  compStoreStrings: string[];
  compGroups:       BUILDER_KMX_COMP_GROUP[];
  compGroupStrings: string[];
}

export class KmxFile {
  public KMX_HEADER:     any;
  public KMX_COMP_STORE: any;
  public KMX_COMP_GROUP: any;
  public KMX_STRING:     any;
  public KMX_FILE:       any;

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

    this.KMX_COMP_GROUP = new r.Struct({
      dpName:     r.uint32le,
      dpKeyArray: r.uint32le,
      dpMatch:    r.uint32le,
      dpNoMatch:  r.uint32le,
      cxKeyArray: r.uint32le,
      fUsingKeys: r.uint32le
    });

    this.KMX_STRING = new r.String(null, 'utf16le');

    this.KMX_FILE = new r.Struct({
      header:           this.KMX_HEADER,
      compStores:       new r.Array(this.KMX_COMP_STORE, 'header.cxStoreArray'),
      compStoreStrings: new r.Array(this.KMX_STRING, 'len'),
      compGroups:       new r.Array(this.KMX_COMP_GROUP, 'header.cxGroupArray'),
      compGroupStrings: new r.Array(this.KMX_STRING, 'len')
    });
  }
}
