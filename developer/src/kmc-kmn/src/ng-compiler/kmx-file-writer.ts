/*
 * Keyman is copyright (C) SIL Global. MIT License.
 *
 * Created by Dr Mark C. Sinclair on 2026-12-04
 *
 * KMC KMN Next Generation Semantic Model Builder KMX file writer (KmxFileWriter)
 */

import { KmxModel } from "./kmx-builder.js";
import { KMX_COMP_GROUP_SIZE, KMX_COMP_KEY_SIZE, KMX_COMP_STORE_SIZE, KMX_HEADER_SIZE, KmxFile } from "./kmx-file.js";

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

export interface KMX_WRITER_COMP_KEY {
  key:        number;
  unused:     number;
  line:       number;
  shiftFlags: number;
  dpOutput:   number;
  dpContext:  number;
}

export interface KMX_WRITER_FILE {
  header:           KMX_WRITER_HEADER;
  compStores:       KMX_WRITER_COMP_STORE[];
  compStoreStrings: string[];
  compGroups:       KMX_WRITER_COMP_GROUP[];
  compGroupStrings: string[];
  compKeys:         KMX_WRITER_COMP_KEY[];
  compKeyStrings:   string[];
}

const CRC32_POLYNOMIAL = 0xEDB88320;

const CRC_TABLE = new Uint32Array(256);

for (let i = 0; i < 256; i++) {
  let crc = i;

  for (let j = 8; j >= 1; j--) {
    crc = (crc & 1)
      ? (crc >>> 1) ^ CRC32_POLYNOMIAL
      : crc >>> 1;
  }

  CRC_TABLE[i] = crc;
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
    const KMX_COMP_KEYS_SIZE          = KMX_COMP_KEY_SIZE * model.compKeys.length;
    const KMX_COMP_KEY_STRINGS_SIZE   = kmxFile.KMX_COMP_KEY_STRINGS.size(
      [...model.compKeyStrings]
    );
    const compStoresOffset        = KMX_HEADER_SIZE;
    const compStoreStringsOffset  = compStoresOffset + KMX_COMP_STORES_SIZE;
    const compGroupsOffset        = compStoreStringsOffset + KMX_COMP_STORE_STRINGS_SIZE;
    const compGroupStringsOffset  = compGroupsOffset + KMX_COMP_GROUPS_SIZE;
    const compKeysOffset          = compGroupStringsOffset + KMX_COMP_GROUP_STRINGS_SIZE;
    const compKeyStringsOffset    = compKeysOffset + KMX_COMP_KEYS_SIZE;
    const eofOffset               = compKeyStringsOffset + KMX_COMP_KEY_STRINGS_SIZE;

    const compStoreStringsOffsets = this.getStringOffsets(compStoreStringsOffset, model.compStoreStrings);
    const compGroupStringsOffsets = this.getStringOffsets(compGroupStringsOffset, model.compGroupStrings);
    const compKeyStringsOffsets   = this.getStringOffsets(compKeyStringsOffset,   model.compKeyStrings);

    const binary = {
      header: {
        dwIdentifier:       model.dwIdentifier,
        dwFileVersion:      model.dwFileVersion,
        dwCheckSum:         0x0,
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
        dpKeyArray: compKeysOffset,
        dpMatch:    compGroup.dpMatch   > 0x0 ? compGroupStringsOffsets[compGroup.dpMatch]   : 0x0,
        dpNoMatch:  compGroup.dpNoMatch > 0x0 ? compGroupStringsOffsets[compGroup.dpNoMatch] : 0x0,
        cxKeyArray: compGroup.cxKeyArray,
        fUsingKeys: compGroup.fUsingKeys
      })),
      compGroupStrings: [...model.compGroupStrings],
      compKeys: model.compKeys.map(compKey => ({
        key:        compKey.key,
        unused:     0x0,
        line:       compKey.line,
        shiftFlags: compKey.shiftFlags,
        dpOutput:   compKeyStringsOffsets[compKey.dpOutput],
        dpContext:  compKeyStringsOffsets[compKey.dpContext]
      })),
      compKeyStrings: [...model.compKeyStrings]
    };
    return binary;
  }

  public write(model: KmxModel): Uint8Array {
    const binary   = this.build(model);
    const kmxFile  = new KmxFile();
    const file     = kmxFile.KMX_FILE.toBuffer(binary);

    const checksum = this.crc32(file);
    new DataView(
      file.buffer,
      file.byteOffset,
      file.byteLength
    ).setUint32(8, checksum, true);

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

  private crc32(buffer: Uint8Array): number {
    let crc = 0xFFFFFFFF;

    for (const byte of buffer) {
      const temp1 = (crc >>> 8) & 0x00FFFFFF;
      const temp2 = CRC_TABLE[(crc ^ byte) & 0xFF];

      crc = (temp1 ^ temp2) >>> 0;
    }

    return crc >>> 0;
  }
}
