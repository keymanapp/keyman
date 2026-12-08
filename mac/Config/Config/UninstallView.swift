/*
 * Keyman is copyright (C) SIL Global. MIT License.
 *
 * Created by Shawn Schantz on 2026-02-26
 *
 * View for uninstalling Keyman
 */

import SwiftUI

struct UninstallView: View {
  @EnvironmentObject var installation: InstallationContainer
  @State private var taskText: String = "[task]"
  @Environment(\.dismiss) private var dismiss
  
  var body: some View {
    VStack(spacing: 16) {
      Text("This will remove Keyman and all associated Keyman keyboards from your system.")
        .multilineTextAlignment(.center)
        .foregroundStyle(.secondary)
        .fixedSize(horizontal: false, vertical: true)
        .frame(maxWidth: .infinity)

      HStack {
        Button("Cancel", role: .cancel) {
          dismiss()
        }
        .keyboardShortcut(.cancelAction)
        
        Button("Uninstall", role: .destructive) {
          Task {
            installation.uninstall()
            dismiss()
         }
        }
        .keyboardShortcut(.defaultAction)
      }
    }
    .padding(24)
    .frame(width: 360)
  }
}

#Preview {
  let installation = InstallationContainer()
  UninstallView()
    .environmentObject(installation)
}
