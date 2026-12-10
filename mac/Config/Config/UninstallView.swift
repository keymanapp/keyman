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
  @Environment(\.dismiss) private var dismiss
  @State private var taskText: String = "[task]"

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
        // App Icon with Caution Badge
        HStack(spacing: 12) {
          ZStack(alignment: .bottomTrailing) {
              Image(nsImage: NSApp.applicationIconImage)
                  .resizable()
                  .frame(width: 64, height: 64)
              
              Image(systemName: "exclamationmark.triangle.fill")
                  .font(.system(size: 24))
                  .symbolRenderingMode(.multicolor) // Yellow triangle + black exclamation mark
                  .shadow(radius: 2)
                  .offset(x: 4, y: 4)
          }

          VStack(alignment: .leading, spacing: 14) {
            Text("Are you sure you want to uninstall Keyman?")
              .font(.headline)
              .multilineTextAlignment(.leading)
              .frame(maxWidth: .infinity, alignment: .leading)
              .fixedSize(horizontal: false, vertical: true)

            Text("This will also remove all Keyman keyboards and settings.\nYou can't undo this action.")
              .font(.subheadline)
              .foregroundStyle(.secondary)
              .multilineTextAlignment(.leading)
              .frame(maxWidth: .infinity, alignment: .leading)
              .fixedSize(horizontal: false, vertical: true)
          }
        }
        .padding(.bottom, 4)

        VStack(alignment: .leading, spacing: 14) {
          HStack(spacing: 12) {
            Spacer()
            
            Button("Cancel") {
              installation.cancelUninstallWithDelay(delayInSeconds: 0.5)
            }
            .keyboardShortcut(.cancelAction)
            .disabled(installation.uninstallInProgress)
            
            Button("Uninstall", role: .destructive) {
              installation.uninstall()
            }
            .keyboardShortcut(.defaultAction)
            .disabled(installation.uninstallInProgress)
          }
          .padding(.top, 8)
        }
        .transition(contentTransition)
        
      case .complete:
        HStack(spacing: 12) {
          Image(systemName: "checkmark.circle.fill")
            .font(.system(size: 40))
            .foregroundStyle(.green)
            .transition(.scale.combined(with: .opacity))
          
          VStack(alignment: .leading, spacing: 14) {
            Text(installation.uninstallState.label)
              .font(.headline)
            
            Text("Keyman has been removed from your system.")
              .font(.callout)
              .foregroundStyle(.secondary)
              .multilineTextAlignment(.leading)
              .frame(maxWidth: .infinity, alignment: .leading)
              .fixedSize(horizontal: false, vertical: true)
          }
        }
        .transition(contentTransition)
        
      case .canceled:
        HStack(spacing: 12) {
          Image(systemName: "xmark.circle.fill")
            .font(.system(size: 40))
            .foregroundStyle(.secondary)
          
          Text(installation.uninstallState.label)
            .font(.headline)
        }
        .transition(contentTransition)
        
      case .permissionDenied:
        HStack(spacing: 12) {
          Image(systemName: "xmark.circle.fill")
            .font(.system(size: 40))
            .foregroundStyle(.secondary)
          
          Text(installation.uninstallState.label)
            .font(.headline)
        }
        .transition(contentTransition)
        
      case .permissionDeniedPreviously:
        VStack(alignment: .leading, spacing: 14) {
          HStack(spacing: 12) {
            Image(systemName: "xmark.circle.fill")
              .font(.system(size: 40))
              .foregroundStyle(.secondary)
            
            VStack(alignment: .leading, spacing: 14) {
              Text(installation.uninstallState.label)
                .font(.headline)
              
              Text("To allow Keyman to uninstall, go to System Settings > Privacy & Security > Automation and enable Finder access for Keyman Configuration.")
                .font(.callout)
                .foregroundStyle(.secondary)
                .multilineTextAlignment(.leading)
                .frame(maxWidth: .infinity, alignment: .leading)
                .fixedSize(horizontal: false, vertical: true)
            }
          }
          
          HStack(spacing: 12) {
            Spacer()

            if installation.uninstallInProgress { ProgressView().controlSize(.small) }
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
          .disabled(installation.uninstallInProgress)
          .padding(.top, 8)
        }
        .transition(contentTransition)
      }
    }
    .padding(24)
    .frame(width: 440)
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
