/*
 * Keyman is copyright (C) SIL Global. MIT License.
 *
 * Created by S. Schmitt on 2025-05-12
 *
 * Read Linux xkb files
 * Convert xkb files to Keyman .kmn
 *
 */

import { CompilerCallbacks, /*CompilerOptions, DeveloperUtilsMessages*/ } from "@keymanapp/developer-utils";
import { ConverterMessages } from '../converter-messages.js';

export interface Xkb_DataObject {
  input: string,
  xkb_keycodes: string,
  xkb_types: string,
  xkb_compatibility: string,
  xkb_symbols: string,
  groupnames: string[],
  definitionLines: string[];
};


export class XkbFileReader {

  constructor(private callbacks: CompilerCallbacks /*,private options: CompilerOptions*/) { };

  //finds a complete key definition line containing key, type and symbols
  // e.g. <AD01>{type[group1]="FOUR_LEVEL_SEMIALPHABETIC",type[group2]="FOUR_LEVEL_SEMIALPHABETIC",symbols[Group1]=[q,Q],symbols[Group2]=[q,Q],};
  // ToDo kmc-convert Key names aren't always 4 uppercase chars (<AE01> vs <ESC>, <CAPS>, <RTSH>, etc.).
  //public static regex_def_univ = /(<[A-Z0-9]{4}>)([^;]*);/g;

  // finds a complete key definition line containing key, type and symbols
  //<AC01>{type[group1]="FOUR_LEVEL_ALPHABETIC",type[group2]="ALPHABETIC",symbols[Group1]=[a,A,ae,AE],symbols[Group3]=[q,Q]};
  public static regex_complete = /(<[a-zA-Z0-9_-]+>)\{(type\[group[1-4]\]="([A-Z_]+)",)*((symbols)\[Group[1-4]\]=\[[^\[\]]+\],*)+\};/;

  // capturing group for blocks starting with xkb_types (=definition of Level types)
  // followed by  xkb_symbols (=definition of output symbols)
  // finds block xkb_types"(unnamed)"{....}; followed by block xkb_symbols"(unnamed)"{...};
  public static regex_block_all = /(xkb_types.*)(xkb_symbols.*)/gm;

  /**
   * Checks if data is valid: it is only valid if first line has 'xkb_symbols "..." {' and if there is a
   * key definition like 'key <AE10>' followed by '{ [..,..,..] }' for each line of the key definition and
   * if there is an additional '};' at the end
   * @param data the refined layout definition
   * @param inputFilename name of the file
   * @returns true if valid; else returns false
   */
  public validate(data: string, inputFilename: string): boolean {
    //ToDo kmc-convert have more errors instead of having Error_InvalidFile several times
    // Todo kmc-convert check if data is emptyTodo check if all blocks are there

    // is it not empty?
    if (!data) {
      this.callbacks.reportMessage(ConverterMessages.Error_InvalidFile({ errorText: inputFilename }));
      return false;
    }

    const block_all = [...data.matchAll(XkbFileReader.regex_block_all)];
    const block_types = block_all[0]?.[1];
    const block_symbols = block_all[0]?.[2];


    // does it have a types block and a xkb_symbols block (blocks[1].length===0) ||
    if (!block_types) {
      this.callbacks.reportMessage(ConverterMessages.Error_InvalidFile({ errorText: inputFilename }));
      return false;
    }
    // does it have a types block and a xkb_symbols block (blocks[1].length===0) ||
    if (!block_symbols) {
      this.callbacks.reportMessage(ConverterMessages.Error_InvalidFile({ errorText: inputFilename }));
      return false;
    }

    // Basic closing structure check
    if (!/};\s*$/.test(data.trim())) {
      this.callbacks.reportMessage(ConverterMessages.Error_InvalidFile({ errorText: inputFilename }));
      return false;
    }

    const lineArray = block_symbols.split('key') ?? [''];

    const regex_symbols = /symbols\[(Group([1234]))\]=\[([^\]]*)\]/gm;

    for (let i = 1; i < lineArray.length; i++) {
      const array_sym = [...lineArray[i].matchAll(regex_symbols)].map((match) => [...match]);
      if (!array_sym) {
        this.callbacks.reportMessage(ConverterMessages.Error_InvalidFile({ errorText: inputFilename }));
        return false;
      }
    }


    // check if structure is like <AC01>{type[group1]="FOUR_LEVEL_ALPHABETIC",type[group2]="ALPHABETIC",symbols[Group1]=[a,A,ae,AE],symbols[Group3]=[q,Q]};
    if (!XkbFileReader.regex_complete.exec(data)) {
      this.callbacks.reportMessage(ConverterMessages.Error_InvalidFile({ errorText: inputFilename }));
      return false;
    }

    /*  const matches = [...data.matchAll(XkbFileReader.regex_def_univ)];
     for (let i = 0; i < matches.length; i++) {
       const converter = new XkbToKmnConverter(this.callbacks, {} as CompilerOptions);
 
       // count of modifiers must be more or equal to count of output
      const modifier_count = converter.getModifier(/([A-Z_]*)(.*)/.exec(matches[i][2])[1])?.length;
       if ((modifier_count > 0) && (modifier_count < (matches[i][2].split(',').length - 1))) {
         this.callbacks.reportMessage(ConverterMessages.Error_InvalidFile({ errorText: inputFilename }));
         console.log('third validate ', i, matches[i][2], "--", modifier_count, matches[i][2].split(',').length - 1);
         return false;
       }
     }*/
    return true;
  }

  public validate2(data: string, inputFilename: string): string[][] | null {
    //ToDo kmc-convert have more errors instead of having Error_InvalidFile several times
    // Todo kmc-convert check if data is emptyTodo check if all blocks are there

    // is it not empty?
    if (!data) {
      this.callbacks.reportMessage(ConverterMessages.Error_InvalidFile({ errorText: inputFilename }));
      return null;
    }

    // Basic closing structure check
    if (!/};\s*$/.test(data.trim())) {
      this.callbacks.reportMessage(ConverterMessages.Error_InvalidFile({ errorText: inputFilename }));
      return null;
    }

    // seperate into 2 blocks
    const block_all = [...data.matchAll(XkbFileReader.regex_block_all)].map((match) => [...match]);
    if (!block_all) {
      this.callbacks.reportMessage(ConverterMessages.Error_InvalidFile({ errorText: inputFilename }));
      return null;
    }
    if (block_all[0].length !== 3)
      return null;

    // is block_types not empty?
    const block_types = block_all[0]?.[1];
    // does it have a types block and a xkb_symbols block (blocks[1].length===0) ||
    if (!block_types) {
      this.callbacks.reportMessage(ConverterMessages.Error_InvalidFile({ errorText: inputFilename }));
      return null;
    }

    // is block_symbols not empty?
    const block_symbols = block_all[0]?.[2];
    // does it have a types block and a xkb_symbols block (blocks[1].length===0) ||
    if (!block_symbols) {
      this.callbacks.reportMessage(ConverterMessages.Error_InvalidFile({ errorText: inputFilename }));
      return null;
    }

    // does block_symbols contain key lines?
    const lineArray = block_symbols?.split('key') ?? [''];
    if (lineArray.length === 0)
      return null;

    block_all.push(lineArray);

    /*const lineArray = data.split('key') ?? [''];

    for (let i = 1; i < lineArray.length; i++) {
      if (!XkbFileReader.regex_complete.exec(lineArray[i])) {
        this.callbacks.reportMessage(ConverterMessages.Error_InvalidFile({ errorText: inputFilename }));
        return null;
      }
    }*/


    /*  // check if structure is like <AC01>{type[group1]="FOUR_LEVEL_ALPHABETIC",type[group2]="ALPHABETIC",symbols[Group1]=[a,A,ae,AE],symbols[Group3]=[q,Q]};
      if (!XkbFileReader.regex_complete.exec(data)) {
        this.callbacks.reportMessage(ConverterMessages.Error_InvalidFile({ errorText: inputFilename }));
        return null;
      }*/

    /*  const matches = [...data.matchAll(XkbFileReader.regex_def_univ)];
     for (let i = 0; i < matches.length; i++) {
       const converter = new XkbToKmnConverter(this.callbacks, {} as CompilerOptions);
 
       // count of modifiers must be more or equal to count of output
      const modifier_count = converter.getModifier(/([A-Z_]*)(.*)/.exec(matches[i][2])[1])?.length;
       if ((modifier_count > 0) && (modifier_count < (matches[i][2].split(',').length - 1))) {
         this.callbacks.reportMessage(ConverterMessages.Error_InvalidFile({ errorText: inputFilename }));
         console.log('third validate ', i, matches[i][2], "--", modifier_count, matches[i][2].split(',').length - 1);
         return false;
       }
     }*/
    return block_all;
  }

  public validate3(data: Xkb_DataObject, inputFilename: string): boolean | null {
    //ToDo kmc-convert have more errors instead of having Error_InvalidFile several times
    // Todo kmc-convert check if data is emptyTodo check if all blocks are there

    // is it not empty?
    if (!data) {
      this.callbacks.reportMessage(ConverterMessages.Error_InvalidFile({ errorText: inputFilename }));
      return null;
    }

    // Basic closing structure check
    if (!/};\s*$/.test(data.input.trim())) {
      this.callbacks.reportMessage(ConverterMessages.Error_InvalidFile({ errorText: inputFilename }));
      return null;
    }

    if (data.xkb_symbols.length === 0)
      return null;
    if (data.xkb_types.length === 0)
      return null;
    if (data.groupnames.length === 0)
      return null;
    if (data.definitionLines.length === 0)
      return null;

    // check if structure is like <AC01>{type[group1]="FOUR_LEVEL_ALPHABETIC",type[group2]="ALPHABETIC",symbols[Group1]=[a,A,ae,AE],symbols[Group3]=[q,Q]};
    for (let i = 0; i < data.definitionLines.length; i++) {
      if (!XkbFileReader.regex_complete.test(data.definitionLines[i])) {
        this.callbacks.reportMessage(ConverterMessages.Error_InvalidFile({ errorText: inputFilename }));
        return null;
      }
    }
    return true;
  }


  /**
   * read the binary data and decode to string
   * @param binaryData data of a xkb file that had been loaded into an Uint8Array<ArrayBufferLike>
   * @returns a string with the decoded data or null if an error occurred
   */
  public read(binaryData: Uint8Array,): string | null {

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
      return cleaned_data;
    }

    catch (err) {
      this.callbacks.reportMessage(ConverterMessages.Error_UnableToRead({ errorText: (err as Error).message }));
      return null;
    }
  }

  public read3(binaryData: Uint8Array,): Xkb_DataObject | null {
    /*
    export interface Xkb_Data {
      input: string,
      xkb_keycodes:string,
      xkb_types:string,
      xkb_compatibility:string,
      xkb_symbols:string,
      definitionLines: string[],
      groupnames: string[]
    };
    */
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


      const inputData: Xkb_DataObject = {
        input: cleaned_data,
        xkb_keycodes: '',
        xkb_types: '',
        xkb_compatibility: '',
        xkb_symbols: '',
        definitionLines: [],
        groupnames: []
      };
      inputData.input = cleaned_data;


      // seperate into 2 blocks
      const block_all = [...inputData.input.matchAll(XkbFileReader.regex_block_all)].map((match) => [...match]);

      inputData.xkb_symbols = block_all[0][2];
      inputData.xkb_types = block_all[0][1];

      // does block_symbols contain key lines?
      const lineArray1 = inputData.xkb_symbols?.split('key') ?? [''];

      // if (!XkbFileReader.regex_complete.test(data.definitionLines[i])) {


      const lineArray = lineArray1.filter((line) => XkbFileReader.regex_complete.test(line));
      inputData.definitionLines = lineArray;

      
      

      //finds a group name e.g. name[group1]="German"
      const regex_groupname = /name\[group[1-4]]="([^"]+)"/g;
      inputData.groupnames = Array.from(inputData.xkb_symbols.matchAll(regex_groupname), match => match[1]);



      return inputData;
    }

    catch (err) {
      this.callbacks.reportMessage(ConverterMessages.Error_UnableToRead({ errorText: (err as Error).message }));
      return null;
    }
  }
}
