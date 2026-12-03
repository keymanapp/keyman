/*
 * Keyman is copyright (C) SIL Global. MIT License.
 *
 * Created by Dr Mark C. Sinclair on 2026-09-24
 *
 * KMC KMN Next Generation Semantic Model Builder (KmxBuilder)
 */

import { ASTNode } from './tree-construction.js';
import { DwFileVersion, DwSystemID, DW_FILE_VERSION_MAP, KMX_FILEID_COMPILED, DwFlags, DwHotKey, VKEY_NAME_MAP } from './kmx-constants.js';
import { NodeType } from './node-type.js';
import { VKeyName } from './kmx-constants.js'
import * as r from 'restructure';

/**
 * The Next Generation Semantic Model Builder for the Keyman Keyboard Language.
 *
 * The KMX Builder builds an in-memory model from the supplied Abstract Syntax Tree (AST).
 */
export class KmxBuilder {
  /** the KmxModel to be built */
  private readonly model = new KmxModel();
  private storeIndex     = 0;
  private groupIndex     = 0;

  /**
   * Construct a KmxBuilder
   */
  public constructor(
    /** the abstract syntax tree (AST) to build from */
    private readonly root: ASTNode
  ) {
  }

  /**
   * Uses the AST to build an in-memory model of a KMN file.
   */
  public build(debug: boolean=true): KmxModel {
    // TODO-NG-COMPILER: errors for invalid AST structure
    // add deprecated COMP_STOREs that are always present
    this.model.compStore.push(new CompStore(DwSystemID.TSS_CUSTOMKEYMANEDITION, '', '0'));
    this.model.compStore.push(new CompStore(DwSystemID.TSS_CUSTOMKEYMANEDITIONNAME, '', 'Keyman'));
    this.storeIndex += 2;

    //TODO-NG-COMPILER: consider including deprecated variables: dwCheckSum, KeyboardID, IsRegistered, version, StartGroup_ANSI
    //TODO-NG-COMPILER: determine KF_AUTOMATICVERSION
    //TODO-NG-COMPILER: determine KF_KMXPLUS

    this.buildStores();

    this.buildGroups(debug);

    this.buildBegins(debug);

    if (debug) { // additional debug stores may have been added
      this.model.cxStoreArray = this.model.compStore.length;
    }

    return this.model;
  }

  private buildStores() {
    this.root.getSoleChildOfType(NodeType.STORES).getChildren().forEach(storeNode => {
      if (storeNode.nodeType === NodeType.NAME) {
        const nameName   = storeNode.getText();
        const nameString = storeNode.getTextOfType(NodeType.STRING);
        this.model.compStore.push(new CompStore(DwSystemID.TSS_NAME, nameName, nameString));
        //TODO-NG-COMPILER: error for duplicate store name
        if (!this.model.storeNames.has(nameName)) {
          this.model.storeNames.set(nameName, this.storeIndex);
          this.storeIndex += 1;
        }
      } else if (storeNode.nodeType === NodeType.VERSION) {
        // TODO-NG-COMPILER: error for invalid or missing version
        const versionName        = storeNode.getText();
        const versionString      = storeNode.getTextOfType(NodeType.STRING);
        this.model.dwFileVersion = this.versionToDwFileVersion(versionString);
        this.model.compStore.push(new CompStore(DwSystemID.TSS_VERSION, versionName, versionString));
        //TODO-NG-COMPILER: error for duplicate store name
        if (!this.model.storeNames.has(versionName)) {
          this.model.storeNames.set(versionName, this.storeIndex);
          this.storeIndex += 1;
        }
      } else if (storeNode.nodeType === NodeType.SHIFTFREESCAPS) {
        //TODO-NG-COMPILER: include code to handle SHIFTFREESCAPS_HEADER, CAPSONONLY_HEADER and CAPSALWAYSOFF_HEADER
        const shiftFreesCapsName   = storeNode.getText();
        const shiftFreesCapsString = storeNode.getTextOfType(NodeType.STRING);
        //TODO-NG-COMPILER: error for invalid or no value
        if (this.stripQuoteMarks(shiftFreesCapsString) === '1') {
          this.model.dwFlags |= DwFlags.KF_SHIFTFREESCAPS;
        }
        this.model.compStore.push(new CompStore(DwSystemID.TSS_SHIFTFREESCAPS, shiftFreesCapsName, shiftFreesCapsString));
        //TODO-NG-COMPILER: error for duplicate store name
        if (!this.model.storeNames.has(shiftFreesCapsName)) {
          this.model.storeNames.set(shiftFreesCapsName, this.storeIndex);
          this.storeIndex += 1;
        }
      } else if (storeNode.nodeType === NodeType.CAPSONONLY) {
        const capsOnOnlyName   = storeNode.getText();
        const capsOnOnlyString = storeNode.getTextOfType(NodeType.STRING);
        //TODO-NG-COMPILER: error for invalid or no value
        if (this.stripQuoteMarks(capsOnOnlyString) === '1') {
          this.model.dwFlags |= DwFlags.KF_CAPSONONLY;
        }
        this.model.compStore.push(new CompStore(DwSystemID.TSS_CAPSONONLY, capsOnOnlyName, capsOnOnlyString));
        //TODO-NG-COMPILER: error for duplicate store name
        if (!this.model.storeNames.has(capsOnOnlyName)) {
          this.model.storeNames.set(capsOnOnlyName, this.storeIndex);
          this.storeIndex += 1;
        }
      } else if (storeNode.nodeType === NodeType.CAPSALWAYSOFF) {
        const capsAlwaysOffName   = storeNode.getText();
        const capsAlwaysOffString = storeNode.getTextOfType(NodeType.STRING);
        //TODO-NG-COMPILER: error for invalid or no value
        if (this.stripQuoteMarks(capsAlwaysOffString) === '1') {
          this.model.dwFlags |= DwFlags.KF_CAPSALWAYSOFF;
        }
        this.model.compStore.push(new CompStore(DwSystemID.TSS_CAPSALWAYSOFF, capsAlwaysOffName, capsAlwaysOffString));
        //TODO-NG-COMPILER: error for duplicate store name
        if (!this.model.storeNames.has(capsAlwaysOffName)) {
          this.model.storeNames.set(capsAlwaysOffName, this.storeIndex);
          this.storeIndex += 1;
        }
      } else if (storeNode.nodeType === NodeType.HOTKEY) {
        //TODO-NG-COMPILER: include code to handle HOTKEY_HEADER
        //TODO-NG-COMPILER: code to handle anything but a single virtual key argument
        const hotKeyName     = storeNode.getText();
        const source         = storeNode.getTextOfType(NodeType.SOURCE);
        const virtualKeyNode = storeNode.getSoleChildOfType(NodeType.VIRTUAL_KEY);
        if (virtualKeyNode) {
          const keyCodeName   = virtualKeyNode.getTextOfType(NodeType.KEY_CODE);
          this.model.dwHotKey = this.getVKeyCode(keyCodeName);
          //TODO-NG-COMPILER: error for invalid key code
          if (this.model.dwHotKey !== VKEY_NAME_MAP.get(VKeyName.K_$00)) {
            const modifierNodes = virtualKeyNode.getChildrenOfType(NodeType.MODIFIER);
            const modifiers     = modifierNodes.map((node) => node.getText());
            if (modifiers.some((modifier) => ['ALT', 'LALT', 'RALT'].includes(modifier))) {
              this.model.dwHotKey |= DwHotKey.HK_ALT;
            }
            if (modifiers.some((modifier) => ['CTRL', 'LCTRL', 'RCTRL'].includes(modifier))) {
              this.model.dwHotKey |= DwHotKey.HK_CTRL;
            }
            if (modifiers.includes('SHIFT')) {
              this.model.dwHotKey |= DwHotKey.HK_SHIFT;
            }
          }
        }
        this.model.compStore.push(new CompStore(DwSystemID.TSS_HOTKEY, hotKeyName, source));
        //TODO-NG-COMPILER: error for duplicate store name
        if (!this.model.storeNames.has(hotKeyName)) {
          this.model.storeNames.set(hotKeyName, this.storeIndex);
          this.storeIndex += 1;
        }
      }
      //TODO-NG-COMPILER: all the other system stores and normal stores
    });
    this.model.cxStoreArray = this.model.compStore.length;
  }

  private stripQuoteMarks(text: string): string {
    return text.replace(/^['"]|['"]$/gm, '');
  }

  private versionToDwFileVersion(text: string): DwFileVersion {
    text = this.stripQuoteMarks(text);
    return DW_FILE_VERSION_MAP.get(Number(text));
  }

  private getVKeyCode(name: string): number {
    //TODO-NG-COMPILER: handle ISO9995
    const normalisedName = name.replace(/\?/g, "$").toUpperCase();

    if (!Object.values(VKeyName).includes(normalisedName as VKeyName)) {
      return VKEY_NAME_MAP.get(VKeyName.K_$00);
    }

    return VKEY_NAME_MAP.get(normalisedName as VKeyName);
  }

  private buildGroups(debug: boolean=true) {
    this.root.getChildrenOfType(NodeType.GROUP).forEach(groupNode => {
      const groupName  = groupNode.getTextOfType(NodeType.GROUPNAME);
      const fUsingKeys = groupNode.getSoleChildOfType(NodeType.USING_KEYS) ? 0x1 : 0x0;
      //TODO-NG-COMPILER: process production rules
      this.model.compGroup.push(new CompGroup(groupName, [], '', '', 0x0, fUsingKeys));
      //TODO-NG-COMPILER: error for duplicate group name
      if (!this.model.groupNames.has(groupName)) {
        this.model.groupNames.set(groupName, this.groupIndex);
        if (debug) {
          this.model.compStore.push(new CompStore(
            DwSystemID.TSS_DEBUG_LINE,
            `G${this.groupIndex} ${groupName}`,
            `${groupNode.token.lineNum}`,
          ));
        }
        this.groupIndex += 1;
      }
    });
    this.model.cxGroupArray = this.model.compGroup.length;
  }

  private buildBegins(debug: boolean=true) {
    //TODO-NG-COMPILER: error if missing or dublicate begin
    this.root.getChildrenOfType(NodeType.BEGIN).forEach(beginNode => {
      //TODO-NG-COMPILER: error if group name missing
      const groupName  = beginNode.getSoleChildOfType(NodeType.USE).getTextOfType(NodeType.GROUPNAME);
      //TODO-NG-COMPILER: error if unknown group name
      const groupIndex = this.model.groupNames.get(groupName);
      if (beginNode.hasChildrenOfType(NodeType.UNICODE)) {
        this.model.startGroup_Unicode = groupIndex;
        if (debug) {
          this.model.compStore.push(new CompStore(
            DwSystemID.TSS_DEBUG_LINE,
            'BUnicode',
            `${beginNode.token.lineNum}`,
          ));
        }
      } else if (beginNode.hasChildrenOfType(NodeType.NEWCONTEXT)) {
        //TODO-NG-COMPILER: is group index stringified?
        this.model.compStore.push(new CompStore(DwSystemID.TSS_BEGIN_NEWCONTEXT, '', `${groupIndex}`));
      } else if (beginNode.hasChildrenOfType(NodeType.POSTKEYSTROKE)) {
        //TODO-NG-COMPILER: is group index stringified?
        this.model.compStore.push(new CompStore(DwSystemID.TSS_BEGIN_POSTKEYSTROKE, '', `${groupIndex}`));
      } else { //ANSI
        this.model.startGroup_ANSI = groupIndex;
        if (debug) {
          this.model.compStore.push(new CompStore(
            DwSystemID.TSS_DEBUG_LINE,
            'BANSI',
            `${beginNode.token.lineNum}`,
          ));
        }
      }
    });
  }
}

/*
 * KmxModel is an in-memory model of a KMX file.
 */
export class KmxModel {
  dwIdentifier = KMX_FILEID_COMPILED;
  dwFileVersion: DwFileVersion;
  dwCheckSum   = 0x0; // deprecated
  keyboardID   = 0x0; // deprecated
  isRegistered = 0x1; // deprecated
  version      = 0x0; // deprecated
  cxStoreArray: number;
  cxGroupArray: number;
  dpStoreArray: number;
  dpGroupArray: number;
  startGroup_ANSI    = 0xFFFFFFFF; // deprecated
  startGroup_Unicode = 0xFFFFFFFF;
  dwFlags            = 0x0;
  dwHotKey           = 0x0;
  dpBitmapOffset     = 0x0;
  dwBitmapSize       = 0x0;
  compStore: CompStore[] = [];
  compGroup: CompGroup[] = [];
  storeNames = new Map<string, number>;
  groupNames = new Map<string, number>;
}

export class CompStore {
  constructor(
    public readonly dwSystemID = DwSystemID.TSS_NONE,
    public readonly dpName     = '',
    public readonly dpString   = '',

  ) {}
}

export class CompGroup {
  constructor(
    public readonly dpName     = '',
    public readonly dpKeyArray: CompKey[] = [],
    public readonly dpMatch    = '',
    public readonly dpNoMatch  = '',
    public readonly cxKeyArray = 0x0,
    public readonly fUsingKeys = 0x0,
  ) {}
}

export class CompKey {
    constructor(
      public readonly key        = 0x0,
      public readonly line       = 0x0,
      public readonly shiftFlags = 0x0,
      public readonly dpOutput   = '',
      public readonly dpContext  = '',
    ) {}
}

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
