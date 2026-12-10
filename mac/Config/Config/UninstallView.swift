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
      switch installation.uninstallState {
      case .idle, .dismissed:
        Text("This will remove Keyman and all associated Keyman keyboards from your system.")
          .font(.subheadline)
          .foregroundStyle(.secondary)
          .multilineTextAlignment(.center)
        
        HStack(spacing: 12) {
          Button("Cancel") {
            installation.cancelUninstallWithDelay(delayInSeconds: 0.5)
          }
          .keyboardShortcut(.cancelAction)
          
          Button("Uninstall", role: .destructive) {
            installation.uninstall()
          }
          .keyboardShortcut(.defaultAction)
        }
        .padding(.top, 8)
        
      case .complete:
        Image(systemName: "checkmark.circle.fill")
          .font(.system(size: 40))
          .foregroundStyle(.green)
          .transition(.scale.combined(with: .opacity))
        
        Text(installation.uninstallState.label)
          .font(.headline)
        
        Text("Keyman has been removed from your system.")
          .font(.caption)
          .foregroundStyle(.secondary)
          .multilineTextAlignment(.center)
        
      case .canceled:
        Image(systemName: "xmark.circle.fill")
          .font(.system(size: 40))
          .foregroundStyle(.secondary)
        
        Text(installation.uninstallState.label)
          .font(.headline)

      case .permissionDenied:
        Image(systemName: "xmark.circle.fill")
          .font(.system(size: 40))
          .foregroundStyle(.secondary)
        
        Text(installation.uninstallState.label)
          .font(.headline)
      }
    }
    .padding(24)
    .frame(width: 320, height: 180)
    .animation(.easeInOut(duration: 0.2), value: installation.uninstallState)
    .onChange(of: installation.uninstallState) { newState in
      if newState == .dismissed {
        installation.resetUninstallState()
        dismiss()
      }
    }
  }
}

#Preview {
  let installation = InstallationContainer()
  UninstallView()
    .environmentObject(installation)
}
