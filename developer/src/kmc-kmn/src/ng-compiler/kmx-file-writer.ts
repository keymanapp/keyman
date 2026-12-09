/*
 * Keyman is copyright (C) SIL Global. MIT License.
 *
 * Created by Dr Mark C. Sinclair on 2026-12-04
 *
 * KMC KMN Next Generation Semantic Model Builder KMX file writer (KmxFileWriter)
 */

import { KmxModel } from "./kmx-builder.js";
import { KmxFile } from "./kmx-file.js";

export interface KMX_WRITER_HEADER {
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

export interface KMX_WRITER_COMP_STORE {
  dwSystemID: number;
  dpName:     number;
  dpString:   number;
}

export interface KMX_WRITER_COMP_GROUP {
  dpName:     number;
  dpKeyArray: number;
  dpMatch:    number;
  dpNoMatch:  number;
  cxKeyArray: number;
  fUsingKeys: number;
}

export interface BUILDER_KMX_FILE {
  header:           KMX_WRITER_HEADER;
  compStores:       KMX_WRITER_COMP_STORE[];
  compStoreStrings: string[];
  compGroups:       KMX_WRITER_COMP_GROUP[];
  compGroupStrings: string[];
}

export class KmxFileWriter {
  private build(model: KmxModel): BUILDER_KMX_FILE {
    return {
      header: {
        dwIdentifier:       model.dwIdentifier,
        dwFileVersion:      model.dwFileVersion,
        dwCheckSum:         model.dwCheckSum,
        keyboardID:         model.keyboardID,
        isRegistered:       model.isRegistered,
        version:            model.version,
        cxStoreArray:       model.cxStoreArray,
        cxGroupArray:       model.cxGroupArray,
        dpStoreArray:       model.dpStoreArray,
        dpGroupArray:       model.dpGroupArray,
        startGroup_ANSI:    model.startGroup_ANSI,
        startGroup_Unicode: model.startGroup_Unicode,
        dwFlags:            model.dwFlags,
        dwHotKey:           model.dwHotKey,
        dpBitmapOffset:     model.dpBitmapOffset,
        dwBitmapSize:       model.dwBitmapSize
      },
      compStores: model.compStores.map(compStore => ({
        dwSystemID: compStore.dwSystemID,
        dpName:     compStore.dpName,
        dpString:   compStore.dpString
      })),
      compStoreStrings: [...model.compStoreStrings],
      compGroups: model.compGroups.map(compGroup => ({
        dpName:     compGroup.dpName,
        dpKeyArray: 0x0,
        dpMatch:    compGroup.dpMatch,
        dpNoMatch:  compGroup.dpNoMatch,
        cxKeyArray: compGroup.cxKeyArray,
        fUsingKeys: compGroup.fUsingKeys
      })),
      compGroupStrings: [...model.compGroupStrings]
    };
  }

  public write(model: KmxModel): Uint8Array {
      const binary  = this.build(model);
      const kmxFile = new KmxFile();
      const file    = new Uint8Array(kmxFile.KMX_FILE.size(binary));
      const data    = kmxFile.KMX_FILE.toBuffer(binary);
      file.set(data, 0);
      return file;
    }
}