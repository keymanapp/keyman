/*
 * Keyman is copyright (C) SIL Global. MIT License.
 *
 * Created by Dr Mark C. Sinclair on 2026-12-04
 *
 * KMC KMN Next Generation Semantic Model Builder KMX file format (KmxFile)
 */

import * as r from 'restructure';

export class KmxFile {
  public KMX_HEADER: any;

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
  }
}
