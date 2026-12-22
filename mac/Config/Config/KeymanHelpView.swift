/*
 * Keyman is copyright (C) SIL Global. MIT License.
 *
 * Created by Shawn Schantz on 2026-12-21
 *
 * For displaying Keyman Help in a webview
 */

import SwiftUI

struct KeymanHelpView: View {
  @StateObject private var navigator = WebNavigator()
  
  // build.sh creates the Help.bundle in the Config folder
  private var helpUrl: URL? {
    Bundle.main.url(forResource: "Help", withExtension: "bundle")?
      .appendingPathComponent("Contents/Resources/index.html")
  }
  
  var body: some View {
    VStack(spacing: 0) {
      HStack(spacing: 12) {
        Button { navigator.goBack() } label: { Image(systemName: "chevron.left") }
          .disabled(!navigator.canGoBack).help("Back")
          .keyboardShortcut("[", modifiers: .command)
        Button { navigator.goForward() } label: { Image(systemName: "chevron.right") }
          .disabled(!navigator.canGoForward).help("Forward")
          .keyboardShortcut("]", modifiers: .command)
        Button { navigator.goHome() } label: { Image(systemName: "house") }
          .help("Home")
        Spacer()
      }
      .padding(.bottom, 12)
      
      if let url = helpUrl {
        PackageContentWebView(packageFileUrl: url, navigator: navigator)
      } else {
        Text("Help not available.").font(.title)
        Spacer()
      }
    }
    .padding()
  }
}
