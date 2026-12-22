/*
 * Keyman is copyright (C) SIL Global. MIT License.
 *
 * Created by Shawn Schantz on 2026-02-26
 *
 * The Configuration Application App object
 */

import SwiftUI
import AppKit
import KeymanSettings
import OSLog
import Sentry

extension Logger {
  private static let configSubsystem = ConfigAppUtil.configBundleId
  static let app = Logger(subsystem: configSubsystem, category: "app")
  static let download   = Logger(subsystem: configSubsystem, category: "download")
}

@main
struct ConfigApp: App {
  @StateObject var settings = SettingsContainer()
  @StateObject var installation = InstallationContainer()
  @Environment(\.openWindow) private var openWindow
  
  init() {
    Logger.app.log("Starting Keyman Configuration, version: \(ConfigAppUtil.versionWithTag, privacy: .public), versionWithTag: \(ConfigAppUtil.versionWithTag, privacy: .public)")
    let sentryDsnUrl = "https://960f8b8e574c46e3be385d60ce8e1fea@o1005580.ingest.sentry.io/5983522"

    // Initialize Sentry only once here
    SentrySDK.start { options in
      options.dsn = sentryDsnUrl
      options.releaseName = ConfigAppUtil.versionGitTag
      options.environment = ConfigAppUtil.sentryEnvironment
    }
  }

  var body: some Scene {
    Window("Keyboards", id: "config") {
      MainConfigView()
        .frame(
          minWidth: 600, maxWidth: 1000,
          minHeight: 400, maxHeight: .infinity
        )
        .environmentObject(settings)
        .onReceive(NotificationCenter.default.publisher(for: .installationRepairStarted)) { notification in
          openWindow(id: "install")
        }
    }
    .windowStyle(.hiddenTitleBar)
    // the size of the window when first opened
    .defaultSize(width: 800, height: 600)
    .windowResizability(.contentSize)
    // config window receives any opened files
    .handlesExternalEvents(matching: ["*"])
    
    Window("Installation", id: "install") {
      MainInstallView()
        .environmentObject(installation)
    }
    .windowStyle(.hiddenTitleBar)
    .windowResizability(.contentSize)
    .defaultSize(width: 600, height: 500)
    // installation window receives no opened files
    .handlesExternalEvents(matching: [])
    .commands {
      CommandGroup(replacing: .appInfo) {
        Button {
          AboutPanelPresenter.showAboutPanel()
        } label: {
          Label("About Keyman Configuration", systemImage: "info.circle")
        }
        Button {
          UninstallPresenter.showUninstallWindow(installation: installation)
        } label: {
          Label("Uninstall Keyman...", systemImage: "trash")
        }
      }
      // include an invisible command group to run when the app boots
      CommandGroup(after: .appInfo) {
        Color.clear
          .frame(width: 0, height: 0)
          .onAppear {
            // this evaluates to true if an installation is still in progress
            if installation.installInProgress || installation.invalidInputMethod {
              Logger.app.log("installation attention needed, opening Installation window")
              openWindow(id: "install")
              NSApp.activate(ignoringOtherApps: true)
            }
          }
      }
      // replace the default Help item which looks for an Apple Help Book
      CommandGroup(replacing: .help) {
        Button("Keyman Help") {
          openWindow(id: "help")
          NSApp.activate(ignoringOtherApps: true)
        }
        .keyboardShortcut("?", modifiers: .command)
      }
    }

    Window("Keyman Help", id: "help") {
      KeymanHelpView()
        .frame(minWidth: 600, minHeight: 400)
    }
    .defaultSize(width: 800, height: 600)
    // help window receives no opened files
    .handlesExternalEvents(matching: [])
    
// for testing purposes
//    Window("Install Test", id: "install-debug") {
//      InstallDebugView()
//        .environmentObject(installation)
//    }
  }
}

@MainActor
private enum AboutPanelPresenter {
  private static var aboutWindow: NSWindow?
  
  static func showAboutPanel() {
    let contentView = AboutPanelView()
    
    let window = aboutWindow ?? makeAboutWindow()
    window.contentView = NSHostingView(rootView: contentView)
    window.center()
    window.makeKeyAndOrderFront(nil)
    aboutWindow = window
    
    NSApp.activate(ignoringOtherApps: true)
  }
  
  private static func makeAboutWindow() -> NSWindow {
    let window = NSWindow(
      contentRect: NSRect(x: 0, y: 0, width: 570, height: 200),
      styleMask: [.titled, .closable],
      backing: .buffered,
      defer: false
    )
    
    window.titleVisibility = .hidden
    window.titlebarAppearsTransparent = true
    window.isReleasedWhenClosed = false
    window.backgroundColor = .windowBackgroundColor
    return window
  }
}

@MainActor
final class UninstallPresenter: NSObject, NSWindowDelegate {
  private static var activePresenter: UninstallPresenter?
  
  static func showUninstallWindow(installation: InstallationContainer) {
    // Prevent opening duplicate modals if already running
    guard activePresenter == nil else { return }
    
    let presenter = UninstallPresenter()
    activePresenter = presenter
    
    let rootView = UninstallView()
      .environmentObject(installation)
      .frame(width: 480) // lock width only
      .fixedSize(horizontal: false, vertical: true) // force SwiftUI to report exact intrinsic height
    
    let hostingController = NSHostingController(rootView: rootView)
    // leave sizingOptions at default so the window resizes when UninstallView changes height

    let window = NSWindow(contentViewController: hostingController)
    window.title = "Uninstall Keyman"
    window.styleMask = [.titled, .closable]
    window.isReleasedWhenClosed = false
    window.isExcludedFromWindowsMenu = true
    window.delegate = presenter

    // force an initial layout pass so window.frame has the exact SwiftUI height before centering
    window.layoutIfNeeded()
    window.center()
    
    NSApp.runModal(for: window)
    window.orderOut(nil)
    activePresenter = nil
  }
  
  // Stops the modal loop when dismissed via @Environment(\.dismiss) or the close button
  func windowWillClose(_ notification: Notification) {
    NSApp.stopModal()
  }
}
