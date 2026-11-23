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


export class XkbFileReader {

  constructor(private callbacks: CompilerCallbacks /*,private options: CompilerOptions*/) { };


  //default xkb_symbols"basic"{ -> xkb_symbols"basic"
  public static regex_Variant_univ = /[\S\s]*(xkb_symbols"[a-z,A-Z,0-9]+"\{)/;

  //public static regex_def_univ = /(key<[A-Z0-9]{4}>)({\[*[^\]]+\]\});/g;
  public static regex_def_univ = /(<[A-Z0-9]{4}>)([^;]*);/g;

  //default xkb_symbols"basic"{key<AE01>{[1,exclam,onesuperior,ex -> xkb_symbols"basic"
  public static regex_all_univ = /xkb_symbols"([a-zA-Z0-9_-]+)"\{(?:<[A-Z0-9]{4}>[^;]*;)*\};/;

  public static regex_level_univ = /(<[A-Z0-9]{4}>)([A-Z_]+),([^;\r?\n]+)/;

  //key<AD04>{[r,R,paragraph,registered]};//plus -> AD04 |  r,R,paragraph,registered
  public static regex_only_out = /key(<[A-Z0-9]{4}>)\{\[([^\]]+)\]\}/;

  //key.type[Group1]="ONE_LEVEL" -> ONE_LEVEL
  public static regex_leveltype = /key.type\[Group[0-9]\]="([A-Z_]*)".*/;

  // key<AE11>{type[Group1]="FOUR_LEVEL_PLUS_LOCK",symbols[Group1]=[ssharp,question,backslash,questiondown,B]}; -> AE11 |  FOUR_LEVEL_PLUS_LOCK  | ssharp,question,backslash,questiondown,B
  public static regex_leveltype_big = /key(<[A-Z0-9]{4}>)\{type\[Group[0-9]\]="([A-Z_]*)",symbols\[Group[0-9]\]=\[([^\}\];]*)\]\};/;

  //<AC09>DEFAULT_LEVEL,l,L,lstroke,Lstroke;
  public static regex_cleaned_data = /((<[a-zA-Z0-9_-]+>)([A-Z_]*,)([a-zA-Z0-9_,]*);)*};/;

  //<AC01>{type[group1]="FOUR_LEVEL_ALPHABETIC",type[group2]="ALPHABETIC",symbols[Group1]=[a,A,ae,AE],symbols[Group3]=[q,Q]};
  public static regex_complete = /(<[a-zA-Z0-9_-]+>)\{(type\[group[1-4]\]="([A-Z_]+)",)*((symbols)\[Group[1-4]\]=\[[^\[\]]+\],*)+\};/;

  /**
   * Checks if data is valid: it is only valid if first line has 'xkb_symbols "..." {' and if there is a
   * key definition like 'key <AE10>' followed by '{ [..,..,..] }' for each line of the key definition and
   * if there is an additional '};' at the end
   * @param data the refined layout definition
   * @param inputFilename name of the file
   * @returns true if valid; else returns false
   */
  public validate(data: string, inputFilename: string): boolean {

    // is it not empty?
    if (!data) {
      this.callbacks.reportMessage(ConverterMessages.Error_InvalidFile({ errorText: inputFilename }));
      return false;
    }

    // does it start with xkb_symbols
    if (!/xkb_symbols\s*"/.test(data)) {
      this.callbacks.reportMessage(ConverterMessages.Error_InvalidFile({ errorText: inputFilename }));
      return false;
    }

    // check if structure is like <AC01>{type[group1]="FOUR_LEVEL_ALPHABETIC",type[group2]="ALPHABETIC",symbols[Group1]=[a,A,ae,AE],symbols[Group3]=[q,Q]};
    if (!XkbFileReader.regex_complete.exec(data)) {
      this.callbacks.reportMessage(ConverterMessages.Error_InvalidFile({ errorText: inputFilename }));
      return false;
    }

    // Basic closing structure check
    if (!/};\s*$/.test(data.trim())) {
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
        replaceAll(/\/\*[\s\S]*?\*\//g, '').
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

}
