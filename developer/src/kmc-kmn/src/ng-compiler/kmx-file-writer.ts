/*
 * Keyman is copyright (C) SIL Global. MIT License.
 *
 * Created by Dr Mark C. Sinclair on 2026-12-04
 *
 * KMC KMN Next Generation Semantic Model Builder KMX file writer (KmxFileWriter)
 */

import { KmxModel } from "./kmx-builder.js";
import { KMX_COMP_GROUP_SIZE, KMX_COMP_STORE_SIZE, KMX_HEADER_SIZE, KmxFile } from "./kmx-file.js";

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

export interface KMX_WRITER_FILE {
  header:           KMX_WRITER_HEADER;
  compStores:       KMX_WRITER_COMP_STORE[];
  compStoreStrings: string[];
  compGroups:       KMX_WRITER_COMP_GROUP[];
  compGroupStrings: string[];
}

export class KmxFileWriter {
  private build(model: KmxModel): KMX_WRITER_FILE {
    const kmxFile = new KmxFile();
    const KMX_COMP_STORES_SIZE        = KMX_COMP_STORE_SIZE * model.cxStoreArray;
    const KMX_COMP_STORE_STRINGS_SIZE = kmxFile.KMX_COMP_STORE_STRINGS.size(
      [...model.compStoreStrings]
    );
    const KMX_COMP_GROUPS_SIZE        = KMX_COMP_GROUP_SIZE * model.cxGroupArray;
    const KMX_COMP_GROUP_STRINGS_SIZE = kmxFile.KMX_COMP_GROUP_STRINGS.size(
      [...model.compGroupStrings]
    );
    const compStoresOffset        = KMX_HEADER_SIZE;
    const compStoreStringsOffset  = compStoresOffset + KMX_COMP_STORES_SIZE;
    const compGroupsOffset        = compStoreStringsOffset + KMX_COMP_STORE_STRINGS_SIZE;
    const compGroupStringsOffset  = compGroupsOffset + KMX_COMP_GROUPS_SIZE;
    const eofOffset               = compGroupStringsOffset + KMX_COMP_GROUP_STRINGS_SIZE;
    const compStoreStringsOffsets = this.getStringOffsets(compStoreStringsOffset, model.compStoreStrings);
    const compGroupStringsOffsets = this.getStringOffsets(compGroupStringsOffset, model.compGroupStrings);
    const binary = {
      header: {
        dwIdentifier:       model.dwIdentifier,
        dwFileVersion:      model.dwFileVersion,
        dwCheckSum:         model.dwCheckSum,
        keyboardID:         model.keyboardID,
        isRegistered:       model.isRegistered,
        version:            model.version,
        cxStoreArray:       model.cxStoreArray,
        cxGroupArray:       model.cxGroupArray,
        dpStoreArray:       compStoresOffset,
        dpGroupArray:       compGroupsOffset,
        startGroup_ANSI:    model.startGroup_ANSI,
        startGroup_Unicode: model.startGroup_Unicode,
        dwFlags:            model.dwFlags,
        dwHotKey:           model.dwHotKey,
        dpBitmapOffset:     eofOffset,
        dwBitmapSize:       model.dwBitmapSize
      },
      compStores: model.compStores.map(compStore => ({
        dwSystemID: compStore.dwSystemID,
        dpName:     compStoreStringsOffsets[compStore.dpName],
        dpString:   compStoreStringsOffsets[compStore.dpString]
      })),
      compStoreStrings: [...model.compStoreStrings],
      compGroups: model.compGroups.map(compGroup => ({
        dpName:     compGroupStringsOffsets[compGroup.dpName],
        dpKeyArray: eofOffset,
        dpMatch:    compGroup.dpMatch   > 0x0 ? compGroupStringsOffsets[compGroup.dpMatch]   : 0x0,
        dpNoMatch:  compGroup.dpNoMatch > 0x0 ? compGroupStringsOffsets[compGroup.dpNoMatch] : 0x0,
        cxKeyArray: compGroup.cxKeyArray,
        fUsingKeys: compGroup.fUsingKeys
      })),
      compGroupStrings: [...model.compGroupStrings]
    };
    return binary;
  }

  public write(model: KmxModel): Uint8Array {
    const binary  = this.build(model);
    const kmxFile = new KmxFile();
    const file    = new Uint8Array(kmxFile.KMX_FILE.size(binary));
    const data    = kmxFile.KMX_FILE.toBuffer(binary);
    file.set(data, 0);
    return file;
  }

  private getStringOffsets(startOffset: number, strings: string[]): number[] {
    const offsets: number[] = [];
    const kmxFile = new KmxFile();
    let offset    = startOffset;
    strings.forEach((string) => {
      offsets.push(offset);
      offset += kmxFile.KMX_STRING.size(string);
    });
    return offsets;
  }
}