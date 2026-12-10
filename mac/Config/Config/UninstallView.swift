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

  private var contentTransition: AnyTransition {
    .asymmetric(
      insertion: .opacity
        .combined(with: .scale(scale: 0.96))
        .animation(.easeOut(duration: 0.2).delay(0.12)),
      removal: .opacity
        .animation(.easeIn(duration: 0.12))
    )
  }

  var body: some View {
    VStack(alignment: .leading, spacing: 14) {
      switch installation.uninstallState {
      case .idle, .dismissed:
        VStack(alignment: .leading, spacing: 14) {
          Text("This will remove Keyman and all associated Keyman keyboards and settings from your system.")
            .font(.subheadline)
            .foregroundStyle(.secondary)
            .multilineTextAlignment(.leading)
            .frame(maxWidth: .infinity, alignment: .leading)
            .fixedSize(horizontal: false, vertical: true)
          
          HStack(spacing: 12) {
            Spacer()
            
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
        }
        .transition(contentTransition)
        
      case .complete:
        VStack(alignment: .leading, spacing: 14) {
          Image(systemName: "checkmark.circle.fill")
            .font(.system(size: 40))
            .foregroundStyle(.green)
            .transition(.scale.combined(with: .opacity))
          
          Text(installation.uninstallState.label)
            .font(.headline)
          
          Text("Keyman has been removed from your system.")
            .font(.caption)
            .foregroundStyle(.secondary)
            .multilineTextAlignment(.leading)
            .frame(maxWidth: .infinity, alignment: .leading)
            .fixedSize(horizontal: false, vertical: true)
        }
        .transition(contentTransition)
        
      case .canceled:
        VStack(alignment: .leading, spacing: 14) {
          Image(systemName: "xmark.circle.fill")
            .font(.system(size: 40))
            .foregroundStyle(.secondary)
          
          Text(installation.uninstallState.label)
            .font(.headline)
        }
        .transition(contentTransition)
        
      case .permissionDenied:
        VStack(alignment: .leading, spacing: 14) {
          Image(systemName: "xmark.circle.fill")
            .font(.system(size: 40))
            .foregroundStyle(.secondary)
          
          Text(installation.uninstallState.label)
            .font(.headline)
        }
        .transition(contentTransition)
        
      case .permissionDeniedPreviously:
        VStack(alignment: .leading, spacing: 14) {
          Image(systemName: "xmark.circle.fill")
            .font(.system(size: 40))
            .foregroundStyle(.secondary)
          
          Text(installation.uninstallState.label)
            .font(.headline)
          
          Text("To allow Keyman to uninstall, go to System Settings > Privacy & Security > Automation and enable Finder access for Keyman Configuration.")
            .font(.subheadline)
            .foregroundStyle(.secondary)
            .multilineTextAlignment(.leading)
            .frame(maxWidth: .infinity, alignment: .leading)
            .fixedSize(horizontal: false, vertical: true)
          
          HStack(spacing: 12) {
            Spacer()

            Button("Cancel") {
              installation.cancelUninstallWithDelay(delayInSeconds: 0.5)
            }
            .keyboardShortcut(.cancelAction)
            
            Button("Open System Settings") {
              openAutomationPrivacySettings()
              installation.resetUninstallState()
            }
            .keyboardShortcut(.defaultAction)
          }
          .padding(.top, 8)
        }
        .transition(contentTransition)
      }
    }
    .padding(24)
    .frame(width: 340)
    .animation(.spring(response: 0.35, dampingFraction: 0.85), value: installation.uninstallState)
    .onChange(of: installation.uninstallState) { newState in
      if newState == .dismissed {
        installation.resetUninstallState()
        dismiss()
      }
    }
  }
  
  func openAutomationPrivacySettings() {
      if let url = URL(string: "x-apple.systempreferences:com.apple.preference.security?Privacy_Automation") {
          NSWorkspace.shared.open(url)
      }
  }
}

#Preview {
  let installation = InstallationContainer()
  UninstallView()
    .environmentObject(installation)
}
