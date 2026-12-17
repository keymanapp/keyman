/*
 * Keyman is copyright (C) SIL Global. MIT License.
 *
 * Created by Dr Mark C. Sinclair on 2026-09-24
 *
 * KMC KMN Next Generation Semantic Model Builder (KmxBuilder)
 */

import { ASTNode } from './tree-construction.js';
import { DwFileVersion, DwSystemID, DW_FILE_VERSION_MAP, KMX_FILEID_COMPILED, DwFlags, DwHotKey, VKEY_NAME_MAP, U_CODE_SENTINEL, U_CODE_NUL, U_CODE_BEEP, ShiftFlags } from './kmx-constants.js';
import { NodeType } from './node-type.js';
import { VKeyName } from './kmx-constants.js'

/**
 * The Next Generation Semantic Model Builder for the Keyman Keyboard Language.
 *
 * The KMX Builder builds an in-memory model from the supplied Abstract Syntax Tree (AST).
 */
export class KmxBuilder {
  /** the KmxModel to be built */
  private readonly model         = new KmxModel();
  private storeNameIndex         = 0;
  private groupNameIndex         = 0;
  private storeStringIndex       = 0;
  private groupStringIndex       = 0;
  private keyIndex               = 0;
  private keyStringIndex         = 0;
  private readonly storeHandlers = new Map<NodeType, (storeNode: ASTNode) => void>([
    //TODO-NG-COMPILER: all the other system stores and normal stores
    [NodeType.CAPSALWAYSOFF,  this.capsAlwaysOffHandler.bind(this)  ],
    [NodeType.CAPSONONLY,     this.capsOnOnlyHandler.bind(this)     ],
    [NodeType.HOTKEY,         this.hotkeyHandler.bind(this)         ],
    [NodeType.MNEMONICLAYOUT, this.mnemonicLayoutHandler.bind(this) ],
    [NodeType.NAME,           this.nameHandler.bind(this)           ],
    [NodeType.SHIFTFREESCAPS, this.shiftFreesCapsHandler.bind(this) ],
    [NodeType.VERSION,        this.versionHandler.bind(this)        ],
  ]);
  //private mnemonic               = false;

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
    this.addCompStore(DwSystemID.TSS_CUSTOMKEYMANEDITION, '', '0');
    this.addCompStore(DwSystemID.TSS_CUSTOMKEYMANEDITIONNAME, '', 'Keyman');

    //TODO-NG-COMPILER: consider including deprecated variables: dwCheckSum, KeyboardID, IsRegistered, version, StartGroup_ANSI
    //TODO-NG-COMPILER: determine KF_AUTOMATICVERSION
    //TODO-NG-COMPILER: determine KF_KMXPLUS

    this.buildStores();

    this.buildGroups(debug);

    this.buildBegins(debug);

    if (debug) { // additional debug stores may have been added
      this.model.cxStoreArray = this.model.compStores.length;
    }

    return this.model;
  }

  private buildStores() {
    //TODO-NG-COMPILER: error for invalid or missing version
    //TODO-NG-COMPILER: include code to handle SHIFTFREESCAPS_HEADER, CAPSONONLY_HEADER and CAPSALWAYSOFF_HEADER
    this.root.getSoleChildOfType(NodeType.STORES).getChildren().forEach(storeNode => {
      const storeHandler = this.storeHandlers.get(storeNode.nodeType);
      //TODO-NG-COMPILER: error if not found
      if (storeHandler) {
        storeHandler(storeNode);
      }
    });
    this.model.cxStoreArray = this.model.compStores.length;
  }

  private capsAlwaysOffHandler(storeNode: ASTNode): void {
    const capsAlwaysOffName   = storeNode.getText();
    const capsAlwaysOffString = this.stripQuoteMarks(storeNode.getTextOfType(NodeType.STRING));
    //TODO-NG-COMPILER: error for invalid or no value
    if (this.stripQuoteMarks(capsAlwaysOffString) === '1') {
      this.model.dwFlags |= DwFlags.KF_CAPSALWAYSOFF;
    }
    this.addCompStore(DwSystemID.TSS_CAPSALWAYSOFF, capsAlwaysOffName, capsAlwaysOffString);
  }

  private capsOnOnlyHandler(storeNode: ASTNode): void {
    const capsOnOnlyName   = storeNode.getText();
    const capsOnOnlyString = this.stripQuoteMarks(storeNode.getTextOfType(NodeType.STRING));
    //TODO-NG-COMPILER: error for invalid or no value
    if (this.stripQuoteMarks(capsOnOnlyString) === '1') {
      this.model.dwFlags |= DwFlags.KF_CAPSONONLY;
    }
    this.addCompStore(DwSystemID.TSS_CAPSONONLY, capsOnOnlyName, capsOnOnlyString);
  }

  private hotkeyHandler(storeNode: ASTNode): void {
    //TODO-NG-COMPILER: include code to handle HOTKEY_HEADER
    //TODO-NG-COMPILER: code to handle anything but a single virtual key argument
    const hotKeyName     = storeNode.getText();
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
    this.addCompStore(DwSystemID.TSS_HOTKEY, hotKeyName, this.model.dwHotKey.toString());
  }

  private mnemonicLayoutHandler(storeNode: ASTNode): void {
    const mnemonicLayoutName   = storeNode.getText();
    const mnemonicLayoutString = this.stripQuoteMarks(storeNode.getTextOfType(NodeType.STRING));
    //TODO-NG-COMPILER: error for invalid or no value
    //this.mnemonic = true;
    this.addCompStore(DwSystemID.TSS_MNEMONIC, mnemonicLayoutName, mnemonicLayoutString);
  }

  private nameHandler(storeNode: ASTNode): void {
    const nameName   = storeNode.getText();
    const nameString = this.stripQuoteMarks(storeNode.getTextOfType(NodeType.STRING));
    this.addCompStore(DwSystemID.TSS_NAME, nameName, nameString);
  }

  private shiftFreesCapsHandler(storeNode: ASTNode): void {
    const shiftFreesCapsName   = storeNode.getText();
    const shiftFreesCapsString = this.stripQuoteMarks(storeNode.getTextOfType(NodeType.STRING));
    //TODO-NG-COMPILER: error for invalid or no value
    if (this.stripQuoteMarks(shiftFreesCapsString) === '1') {
      this.model.dwFlags |= DwFlags.KF_SHIFTFREESCAPS;
    }
    this.addCompStore(DwSystemID.TSS_SHIFTFREESCAPS, shiftFreesCapsName, shiftFreesCapsString);
  }

  private versionHandler(storeNode: ASTNode): void {
    const versionName        = storeNode.getText();
    const versionString      = this.stripQuoteMarks(storeNode.getTextOfType(NodeType.STRING));
    this.model.dwFileVersion = this.versionToDwFileVersion(versionString);
    this.addCompStore(DwSystemID.TSS_VERSION, versionName, versionString);
  }

  private addCompStore(dwSystemID: DwSystemID, dpName: string, dpString: string) {
    //TODO: error if dpName or dpString are null or undefined
    //TODO-NG-COMPILER: error for duplicate store name
    if (!this.model.storeNames.has(dpName.toLowerCase())) {
      // dpString output before dpName in KMX
      this.model.compStoreStrings.push(dpString);
      this.model.compStoreStrings.push(dpName);
      this.model.compStores.push(new CompStore(
        dwSystemID,
        this.storeStringIndex+1,
        this.storeStringIndex
      ));
      if (dpName.length > 0 && dwSystemID !== DwSystemID.TSS_DEBUG_LINE) {
        this.model.storeNames.set(dpName.toLowerCase(), this.storeNameIndex);
        this.storeNameIndex += 1;
      }
      this.storeStringIndex += 2; // dpName, dpString
    }
  }

  private stripQuoteMarks(text: string): string {
    return text.replace(/^(['"])(.*)\1$/, '$2');
  }

  private versionToDwFileVersion(text: string): DwFileVersion {
    return DW_FILE_VERSION_MAP.get(Number(this.stripQuoteMarks(text)));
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
      const groupName            = groupNode.getTextOfType(NodeType.GROUPNAME);
      const fUsingKeys           = groupNode.getSoleChildOfType(NodeType.USING_KEYS) ? 0x1 : 0x0;
      const startKeyIndex        = this.keyIndex;
      const [dpMatch, dpNoMatch] = this.buildProductions(groupNode);
      this.addCompGroup(
        groupName,
        startKeyIndex,
        dpMatch,
        dpNoMatch,
        this.keyIndex-startKeyIndex,
        fUsingKeys,
        debug,
        groupNode.token.lineNum
      );
    });
    this.model.cxGroupArray = this.model.compGroups.length;
  }

  private buildProductions(groupNode: ASTNode, debug: boolean=true): [string, string] {
    const dpMatch   = '';
    const dpNoMatch = '';
    groupNode.getChildrenOfType(NodeType.PRODUCTION).forEach(prodNode => {
      const lhsNode     = prodNode.getSoleChildOfType(NodeType.LHS);
      const rhsNode     = prodNode.getSoleChildOfType(NodeType.RHS);
      const matchNode   = lhsNode.getSoleChildOfType(NodeType.MATCH);
      const noMatchNode = lhsNode.getSoleChildOfType(NodeType.NOMATCH);
      if (matchNode) {
        //TODO-NG-COMPILER: complete match processing
      } else if (noMatchNode) {
        //TODO-NG-COMPILER: complete nomatch processing
      } else if (
          lhsNode.numberOfChildren() === 2 &&
          lhsNode.hasSoleChildOfType(NodeType.NUL) &&
          lhsNode.hasSoleChildOfType(NodeType.KEYSTROKE) &&
          lhsNode.getSoleChildOfType(NodeType.KEYSTROKE).hasSoleChild() &&
          lhsNode.getSoleChildOfType(NodeType.KEYSTROKE).hasSoleChildOfType(NodeType.STRING)) {
        // e.g. nul + 'a' > 'b'
        //TODO-NG-COMPILER: check key is single character
        const keyStringNode    = lhsNode.getSoleChildOfType(NodeType.KEYSTROKE).getSoleChildOfType(NodeType.STRING);
        const keyString        = this.stripQuoteMarks(keyStringNode.getText());
        const key              = keyString.charCodeAt(0);
        const dpOutput         = this.processRhsNode(rhsNode);
        const dpContext        = `${U_CODE_SENTINEL}${U_CODE_NUL}`;
        this.addCompKey(key, keyStringNode.token.lineNum, 0x0, dpOutput, dpContext);
      } else if (
          lhsNode.numberOfChildren() === 2 &&
          lhsNode.hasSoleChildOfType(NodeType.INPUT_CONTEXT) &&
          lhsNode.getSoleChildOfType(NodeType.INPUT_CONTEXT).hasSoleChild() &&
          lhsNode.getSoleChildOfType(NodeType.INPUT_CONTEXT).hasSoleChildOfType(NodeType.STRING) &&
          lhsNode.hasSoleChildOfType(NodeType.KEYSTROKE) &&
          lhsNode.getSoleChildOfType(NodeType.KEYSTROKE).hasSoleChild() &&
          lhsNode.getSoleChildOfType(NodeType.KEYSTROKE).hasSoleChildOfType(NodeType.STRING)) {
        // e.g. 'b' + 'a' > 'c'
        //TODO-NG-COMPILER: check key is single character
        const keyStringNode    = lhsNode.getSoleChildOfType(NodeType.KEYSTROKE).getSoleChildOfType(NodeType.STRING);
        const keyString        = this.stripQuoteMarks(keyStringNode.getText());
        const key              = keyString.charCodeAt(0);
        const dpOutput         = this.processRhsNode(rhsNode);
        const inputContextNode = lhsNode.getSoleChildOfType(NodeType.INPUT_CONTEXT);
        const dpContext        = this.stripQuoteMarks(inputContextNode.getTextOfType(NodeType.STRING));
        this.addCompKey(key, keyStringNode.token.lineNum, 0x0, dpOutput, dpContext);
      } else if (
          lhsNode.hasSoleChild() &&
          lhsNode.hasSoleChildOfType(NodeType.KEYSTROKE) &&
          lhsNode.getSoleChildOfType(NodeType.KEYSTROKE).hasSoleChild() &&
          lhsNode.getSoleChildOfType(NodeType.KEYSTROKE).hasSoleChildOfType(NodeType.STRING)) {
        // e.g. + 'a' > 'd'
        //TODO-NG-COMPILER: check key is single character
        const keyStringNode = lhsNode.getSoleChildOfType(NodeType.KEYSTROKE).getSoleChildOfType(NodeType.STRING);
        const keyString     = this.stripQuoteMarks(keyStringNode.getText());
        const key           = keyString.charCodeAt(0);
        const dpOutput      = this.processRhsNode(rhsNode);
        this.addCompKey(key, keyStringNode.token.lineNum, 0x0, dpOutput, '');
      } else if (
          lhsNode.hasSoleChild() &&
          lhsNode.hasSoleChildOfType(NodeType.KEYSTROKE) &&
          lhsNode.getSoleChildOfType(NodeType.KEYSTROKE).hasSoleChild() &&
          lhsNode.getSoleChildOfType(NodeType.KEYSTROKE).hasSoleChildOfType(NodeType.VIRTUAL_KEY)) {
        // e.g. + [K_1] > beep
        const virtualKeyNode    = lhsNode.getSoleChildOfType(NodeType.KEYSTROKE).getSoleChildOfType(NodeType.VIRTUAL_KEY);
        const keyCodeNode       = virtualKeyNode.getSoleChildOfType(NodeType.KEY_CODE);
        const [key, shiftFlags] = this.processVirtualKey(virtualKeyNode);
        const dpOutput          = this.processRhsNode(rhsNode);
        this.addCompKey(key, keyCodeNode.token.lineNum, shiftFlags, dpOutput, '');
      }
    });
    return [dpMatch, dpNoMatch];
  }

  private processRhsNode(rhsNode: ASTNode): string {
    let dpOutput = '';
    if (rhsNode.hasSoleChild()) {
      if (rhsNode.hasSoleChildOfType(NodeType.STRING)) {
        dpOutput = this.stripQuoteMarks(rhsNode.getTextOfType(NodeType.STRING));
      } else if (rhsNode.hasSoleChildOfType(NodeType.BEEP)) {
        dpOutput = `${U_CODE_SENTINEL}${U_CODE_BEEP}`;
      } else if (rhsNode.hasSoleChildOfType(NodeType.U_CHAR)) {
        dpOutput = this.unicodeToChar(rhsNode.getTextOfType(NodeType.U_CHAR));
      }
    } else {
      if (rhsNode.hasAllChildrenOfType(NodeType.U_CHAR)) {
        dpOutput = rhsNode.getChildren()
          .map(child => this.unicodeToChar(child.getText()))
          .join('');
      }
    }
    return dpOutput;
  }

  private unicodeToChar(code: string): string {
    return String.fromCodePoint(parseInt(code.substring(2), 16));
  }

  private processVirtualKey(virtualKeyNode: ASTNode): [number, number] {
    const keyCodeName = virtualKeyNode.getTextOfType(NodeType.KEY_CODE);
    const key         = this.getVKeyCode(keyCodeName);
    let shiftFlags = 0x0;
    //TODO-NG-COMPILER: error for invalid key code
    if (key !== VKEY_NAME_MAP.get(VKeyName.K_$00)) {
      const modifierNodes = virtualKeyNode.getChildrenOfType(NodeType.MODIFIER);
      const modifiers     = modifierNodes.map((node) => node.getText());
      //TODO-NG-COMPILER: error for invalid shift flag combinations
      if (modifiers.some((modifier) => ['LCTRL', 'RCTRL', 'LALT', 'RALT', ].includes(modifier))) { // chiral
        if (modifiers.includes('LCTRL')) {
          shiftFlags |= ShiftFlags.LCTRLFLAG;
        } else if (modifiers.includes('RCTRL')){
          shiftFlags |= ShiftFlags.RCTRLFLAG;
        }
        if (modifiers.includes('LALT')) {
          shiftFlags |= ShiftFlags.LALTFLAG;
        } else if (modifiers.includes('RALT')){
          shiftFlags |= ShiftFlags.RALTFLAG;
        }
      } else if (modifiers.some((modifier) => ['CTRL', 'ALT'].includes(modifier))) { // non-chiral
        if (modifiers.includes('CTRL')) {
          shiftFlags |= ShiftFlags.K_CTRLFLAG;
        }
        if (modifiers.includes('ALT')) {
          shiftFlags |= ShiftFlags.K_ALTFLAG;
        }
      }
      if (modifiers.includes('SHIFT')) {
        shiftFlags |= ShiftFlags.K_SHIFTFLAG;
      }
      if (modifiers.includes('CAPS')) {
        shiftFlags |= ShiftFlags.CAPITALFLAG;
      } else if (modifiers.includes('NCAPS')){
        shiftFlags |= ShiftFlags.NOTCAPITALFLAG;
      }
      // additional flags are not supported by Lexer
      shiftFlags |= ShiftFlags.ISVIRTUALKEY
      //TODO-NG-COMPILER: handle virtual character keys
    }
    return [key, shiftFlags];
  }

  private addCompGroup(
    dpName:     string,
    dpKeyArray: number,
    dpMatch:    string,
    dpNoMatch:  string,
    cxKeyArray: number,
    fUsingKeys: number,
    debug:      boolean = true,
    lineNum:    number  = 0
  ) {
    //TODO: error if dpName, dpMatch, dpNoMatch are null or undefined
    //TODO: error if dpName zero length
    //TODO-NG-COMPILER: error for duplicate group name
    if (!this.model.groupNames.has(dpName)) {
      const dpNameIndex = this.groupStringIndex;
      this.groupStringIndex += 1;
      this.model.compGroupStrings.push(dpName);
      let dpMatchIndex   = 0;
      let dpNoMatchIndex = 0;
      if (dpMatch.length > 0) {
        this.model.compGroupStrings.push(dpMatch);
        dpMatchIndex = this.groupStringIndex;
        this.groupStringIndex += 1;
      }
      if (dpNoMatch.length > 0) {
        this.model.compGroupStrings.push(dpNoMatch);
        dpNoMatchIndex = this.groupStringIndex;
        this.groupStringIndex += 1;
      }
      this.model.compGroups.push(new CompGroup(
        dpNameIndex,
        dpKeyArray,
        dpMatchIndex,
        dpNoMatchIndex,
        cxKeyArray,
        fUsingKeys
      ));
      this.model.groupNames.set(dpName, this.groupNameIndex);
      if (debug) {
        this.addCompStore(DwSystemID.TSS_DEBUG_LINE, `G${this.groupNameIndex} ${dpName}`, `${lineNum}`);
      }
      this.groupNameIndex += 1;
    }
  }

  private addCompKey(
    key:        number,
    line:       number,
    shiftFlags: number,
    dpOutput:   string,
    dpContext:  string
  ) {
    //TODO: error if dpOutput, dpContext are null or undefined
    this.model.compKeyStrings.push(dpOutput);
    const dpOutputIndex  = this.keyStringIndex;
    this.keyStringIndex += 1;
    this.model.compKeyStrings.push(dpContext);
    const dpContextIndex = this.keyStringIndex;
    this.keyStringIndex += 1;
    this.model.compKeys.push(new CompKey(
      key,
      line,
      shiftFlags,
      dpOutputIndex,
      dpContextIndex
    ));
    this.keyIndex += 1;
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
          this.addCompStore(DwSystemID.TSS_DEBUG_LINE, 'BUnicode', `${beginNode.token.lineNum}`);
        }
      } else if (beginNode.hasChildrenOfType(NodeType.NEWCONTEXT)) {
        //TODO-NG-COMPILER: is group index stringified?
        this.addCompStore(DwSystemID.TSS_BEGIN_NEWCONTEXT, '', `${groupIndex}`);
      } else if (beginNode.hasChildrenOfType(NodeType.POSTKEYSTROKE)) {
        //TODO-NG-COMPILER: is group index stringified?
        this.addCompStore(DwSystemID.TSS_BEGIN_POSTKEYSTROKE, '', `${groupIndex}`);
      } else { //ANSI
        this.model.startGroup_ANSI = groupIndex;
        if (debug) {
          this.addCompStore(DwSystemID.TSS_DEBUG_LINE, 'BANSI', `${beginNode.token.lineNum}`);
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
  compStores: CompStore[] = [];
  compGroups: CompGroup[] = [];
  compKeys:   CompKey[]   = [];
  compStoreStrings: string[] = [];
  compGroupStrings: string[] = [];
  compKeyStrings:   string[] = [];
  storeNames = new Map<string, number>;
  groupNames = new Map<string, number>;
}

export class CompStore {
  constructor(
    public readonly dwSystemID = DwSystemID.TSS_NONE,
    public readonly dpName     = 0,
    public readonly dpString   = 0,
  ) {}
}

export class CompGroup {
  constructor(
    public readonly dpName     = 0,
    public readonly dpKeyArray = 0,
    public readonly dpMatch    = 0,
    public readonly dpNoMatch  = 0,
    public readonly cxKeyArray = 0,
    public readonly fUsingKeys = 0x0,
  ) {}
}

export class CompKey {
    constructor(
      public readonly key        = 0x0,
      public readonly line       = 0,
      public readonly shiftFlags = 0x0,
      public readonly dpOutput   = 0,
      public readonly dpContext  = 0,
    ) {}
}
