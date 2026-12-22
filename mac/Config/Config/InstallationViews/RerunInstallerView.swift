/*
 * Keyman is copyright (C) SIL Global. MIT License.
 *
 * Created by Eli Schantz on 2026-07-21
 *
 * View used for directing the user to rerun the installer.
 * This is in the case that the input method needs to be restored.
 */

import SwiftUI
import AppKit
internal import UniformTypeIdentifiers

struct RerunInstallerView: View {
  @EnvironmentObject var installation: InstallationContainer
  let namespace: Namespace.ID
  
  var body: some View {
    VStack {
      Text("Missing Keyman Components")
        .font(.title)
        .bold()
        .frame(maxWidth: .infinity, alignment: .center)
        .matchedGeometryEffect(id: "title", in: namespace)
      GradientDivider(namespace: namespace)
      
      Form {
        HStack {
          Spacer()
            Image(systemName: "wrench.and.screwdriver.fill")
              .font(.system(size: 100))
              .symbolRenderingMode(.palette)
              .foregroundStyle(
                  Color("Keyman Blue"),     // first color for the wrench
                  Color("Keyman Orange")    // second color for the screwdriver
              )
              .padding(.bottom, 16)
          Spacer()
        }

        // create the message by passing the website URL to the localized string
        Text(.installNeededMessage(websiteUrl: installation.keymanWebSiteUrl))
          .multilineTextAlignment(.leading)
          .foregroundStyle(.secondary)
      }
      .formStyle(.grouped)
      
      HStack {
        Text("Run Keyman installer")
          .font(.title2)
          .frame(maxWidth: .infinity, alignment: .leading)
        NavigationButton(action: .dismiss)
      }
    }
  }
}
