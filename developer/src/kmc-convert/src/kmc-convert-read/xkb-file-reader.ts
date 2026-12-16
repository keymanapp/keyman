/*
 * Keyman is copyright (C) SIL Global. MIT License.
 *
 * Created by S. Schmitt on 2025-05-12
 *
 * Read Linux' xkb files
 * Convert xkb files to Keyman .kmn
 *
 */

import { CompilerCallbacks } from "@keymanapp/developer-utils";
import { ConverterMessages } from '../converter-messages.js';


/**
 * Interface to hold data read from the xkb file.
 * It contains alltxt of the xkb file seperated into blocks (xkb_types, xkb_symbols,...)
 */
export interface Xkb_DataObject {
  /*TODO kmc-convert needed? */
  input: string,

  /*TODO kmc-convert needed? */
  xkb_keycodes: string,
  /**
   * a string containing the definition of all used LEVEL
   */
  xkb_types: string,
  /*TODO kmc-convert needed? */
  xkb_compatibility: string,
  /**
   *  * a string containing the definition of output(symbols) per level and group
   */
  xkb_symbols: string,
  /**
   * an array of all used languages(groups) in the xkb file
   */
  groups: string[],
  /**
   * an array of complete dataset per key containing key, level and output e.g.
   * <AC01>{type[group1]="FOUR_LEVEL_ALPHABETIC",symbols[Group1]=[a,A,ae,AE]};
   */
  keyDefinitionLines: string[];
}


export class XkbFileReader {

  constructor(private callbacks: CompilerCallbacks /*,private options: CompilerOptions*/) { }

  // finds a complete key definition line containing key, type and symbols
  //<AC01>{type[group1]="FOUR_LEVEL_ALPHABETIC",type[group2]="ALPHABETIC",symbols[Group1]=[a,A,ae,AE],symbols[Group2]=[q,Q]};
  public static regex_complete = /(<[a-zA-Z0-9_-]+>)\{(type\[group[1-4]\]="([A-Z_]+)",)*((symbols)\[Group[1-4]\]=\[[^\[\]]+\],*)+\};/;

  // capturing group for blocks starting with 'xkb_types' (=definition of Level types)
  // followed by  xkb_symbols (=definition of output symbols)
  // finds block xkb_types"(unnamed)"{....}; followed by block xkb_symbols"(unnamed)"{...};
  public static regex_block_all = /(xkb_types.*)(xkb_symbols.*)/g;

  //finds group names e.g. in name[group1]="German"
  public static regex_groupname = /name\[group[1-4]]="([^"]+)"/g;


  /**
    * Checks if data is valid: it is only valid if first line has 'xkb_symbols "..." {' and if there is a
    * key definition like 'key <AE10>' followed by '{ [..,..,..] }' for each line of the key definition and
    * if there is an additional '};' at the end
    * @param data the refined layout definition
    * @param inputFilename name of the file
    * @returns true if valid; else returns false
    */
  public validate(data: Xkb_DataObject, inputFilename: string): boolean {

    // is it not empty?
    if ((!data) || (!data.input)) {
      this.callbacks.reportMessage(ConverterMessages.Error_InvalidFile({ errorText: inputFilename }));
      return false;
    }

    // does it contain whitespaces
    if (/\s/.test(data.input)) {
      this.callbacks.reportMessage(ConverterMessages.Error_InvalidFile({ errorText: inputFilename }));
      return false;
    }

    // Basic closing structure check
    if (!/};\s*$/.test(data.input.trim())) {
      this.callbacks.reportMessage(ConverterMessages.Error_InvalidFile({ errorText: inputFilename }));
      return false;
    }

    // are necessary fields not empty?
    if ((data.xkb_symbols.length === 0)
      || (data.xkb_types.length === 0)
      || (data.groups.length === 0)
      || (data.keyDefinitionLines.length === 0)) {
      this.callbacks.reportMessage(ConverterMessages.Error_InvalidFile({ errorText: inputFilename }));
      return false;
    }

    // is structure of keyDefinitionLines like
    // <AC01>{type[group1]="FOUR_LEVEL_ALPHABETIC",symbols[Group1]=[a,A,ae,AE]};
    for (let i = 0; i < data.keyDefinitionLines.length; i++) {
      if (!XkbFileReader.regex_complete.test(data.keyDefinitionLines[i])) {
        this.callbacks.reportMessage(ConverterMessages.Error_InvalidFile({ errorText: inputFilename }));
        return false;
      }
    }

    // TODO kmc-convert  // count of modifiers must be more or equal to count of output
    /*  
      const matches = [...data.matchAll(XkbFileReader.regex_def_univ)];
       for (let i = 0; i < matches.length; i++) {
         const converter = new XkbToKmnConverter(this.callbacks, {} as CompilerOptions);
  
         // count of modifiers must be more or equal to count of output
        const modifier_count = converter.getModifier(/([A-Z_]*)(.*)/.exec(matches[i][2])[1])?.length;
         if ((modifier_count > 0) && (modifier_count < (matches[i][2].split(',').length - 1))) {
           this.callbacks.reportMessage(ConverterMessages.Error_InvalidFile({ errorText: inputFilename }));
           console.log('third validate ', i, matches[i][2], "--", modifier_count, matches[i][2].split(',').length - 1);
           return false;
         }
       }
    */

    return true;
  }

  /**
   * read the binary data decode to string, seperate and return in an object
   * @param binaryData data of a xkb file that had been loaded into an Uint8Array<ArrayBufferLike>
   * @returns an object with the decoded and cleaned data or null if an error occurred
   */
  public read(binaryData: Uint8Array,): Xkb_DataObject | null {

    try {
      // read data + decode to string
      const data = new TextDecoder().decode(binaryData);

      //remove comments /*..*/ then // then whitespace
      const cleaned_data = data.
        replace(/\/\*[\s\S]*?\*\//g, '').
        replace(/\/\/.*/gm, '').
        replace(/\s+/g, '');

      if (!cleaned_data) {
        this.callbacks.reportMessage(ConverterMessages.Error_UnableToParse());
        return null;
      }

      // seperate into 2 blocks: types and symbols
      const blocks = [...cleaned_data.matchAll(XkbFileReader.regex_block_all)];

      if (blocks.length === 0 || blocks[0].length !== 3) {
        this.callbacks.reportMessage(ConverterMessages.Error_UnableToParse());
        return null;
      }
      // split block_symbols into correct key lines
      const lineArray_unfiltered = blocks[0][2]?.split('key') ?? [''];
      const lineArray = lineArray_unfiltered.filter((line) => XkbFileReader.regex_complete.test(line));
      if (lineArray.length === 0) {
        this.callbacks.reportMessage(ConverterMessages.Error_UnableToParse());
        return null;
      }

      // find group names from symbols block  e.g. name[group1]="German"
      const groupNames = Array.from(blocks[0][2].matchAll(XkbFileReader.regex_groupname), match => match[1]);
      if (groupNames.length === 0) {
        this.callbacks.reportMessage(ConverterMessages.Error_UnableToParse());
        return null;
      }

      const inputData: Xkb_DataObject = {
        input: cleaned_data,
        xkb_keycodes: '',
        xkb_compatibility: '',
        xkb_types: blocks[0][1],
        xkb_symbols: blocks[0][2],
        keyDefinitionLines: lineArray,
        groups: groupNames
      };

      return inputData;
    }

    catch (err) {
      this.callbacks.reportMessage(ConverterMessages.Error_UnableToRead({ errorText: (err as Error).message }));
      return null;
    }
  }
}
