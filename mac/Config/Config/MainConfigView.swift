/*
 * Keyman is copyright (C) SIL Global. MIT License.
 *
 * Created by Gabriel Schantz on 2026-06-29
 *
 * Main view used for configuring Keyman
 */

import SwiftUI
import KeymanSettings
import OSLog
import Sentry

enum ConfigPage { case keyboards, help }

struct MainConfigView: View {
  
  @EnvironmentObject var settings: SettingsContainer
  // visibilty state for the add package sheet
  @State private var isShowingAddKeyboardSheet = false
  // used to identify the expanded KeymanPackage id
  // both single and multi package views share the same state variable so only a single disclosure group is expanded at once
  @State private var expandedPackageID: UUID? = nil
  @State private var selectedPage: ConfigPage = .keyboards
  @State private var packageSelectedForHelpUrl: URL? = nil
  
  // for drag and drop package installation
  @State private var packageInstallHelper: PackageInstallHelper? = nil
  @State private var isShowingDropKmpAlert = false
  @State private var alertMessage = ""
  @State private var isHovering = false
  
  // item being targeted for deletion
  @State private var idToDelete: UUID? = nil

  // to track all the IDs so we can detect when a new one is added and expand it
  @State private var knownPackageIDs: Set<UUID> = []
  
  // to navigate our way around the webview
  @StateObject private var helpNavigator = WebNavigator()
  
  private var packageNameToDelete: String {
    guard let uuid = idToDelete else { return "this item" }
    guard let package = settings.findInstalledPackage(with: uuid) else { return "this item" }
    return package.packageName
  }

  @Environment(\.colorScheme) var colorScheme
  var canvasColor: Color {
    colorScheme == .dark ? Color(white: 0.12) : Color(white: 0.92)
  }

  /**
   * Assigns packageSelectedForHelpUrl the url argument and changes the selected page to the help page
   */
  public func showHelpPage(for url: URL) {
    packageSelectedForHelpUrl = url
    helpNavigator.homeUrl = url
    selectedPage = .help
  }
  
  /**
   * Begin installation of a .kmp file, either dropped on the view or opened from Finder.
   * Presents PackageConfirmationView on success, or the failure alert on error.
   */
  private func beginKmpInstall(url: URL) -> Bool {
    do {
      packageInstallHelper = try settings.initiateKmpFileInstallation(at: url)
      return true
    } catch {
      self.alertMessage = error.localizedDescription
      self.isShowingDropKmpAlert = true
      return false
    }
  }

  private var allPackageIDs: [UUID] {
    settings.singleKeyboardPackages.map(\.id) + settings.multiKeyboardPackages.map(\.id)
  }
  
  var body: some View {
    ZStack {
      keyboardsPage
        .opacity(selectedPage == .keyboards ? 1 : 0)
        .allowsHitTesting(selectedPage == .keyboards)
      helpPage
        .opacity(selectedPage == .help ? 1 : 0)
        .allowsHitTesting(selectedPage == .help)
        .disabled(selectedPage != .help)  
    }
    .animation(.easeInOut(duration: 0.2), value: selectedPage)
    .background(canvasColor.ignoresSafeArea())
    .onOpenURL { url in
      // only handle files
      guard url.isFileURL else { return }
      
      // only handle if we are not busy with an install
      guard packageInstallHelper == nil,
            !isShowingAddKeyboardSheet,
            !settings.isInstallationInProgress() else {
        Logger.app.info("ignoring opened kmp file '\(url.lastPathComponent, privacy: .public)', installation already in progress")
        return
      }
      
      NSApp.activate(ignoringOtherApps: true)
      
      Logger.app.info("opened kmp file: \(url.lastPathComponent, privacy: .public)")
      selectedPage = .keyboards   // show the Keyboards page so the confirmation sheet and new row are visible
      _ = beginKmpInstall(url: url)
    }
  }
  
  private var keyboardsPage: some View {
    VStack(spacing: 0) {
      // uncomment this Button to force sentry error (must edit scheme and disable 'Debug executable' to test)
      /*
       Button("Capture Sentry Error") {
       let testError = NSError(domain: "SentryTest", code: 404, userInfo: [NSLocalizedDescriptionKey: "Testing Sentry from Keyman Config on Mac"])
       SentrySDK.capture(error: testError)
       }
       .padding()
       .buttonStyle(.borderedProminent)
       .tint(.red)
       */
      // the add keyboard button
      LabelButtonView(
        action: { isShowingAddKeyboardSheet = true },
        label: "Add Keyboard",
        systemImage: "plus",
        font: .title3
      )
      .clipShape(.capsule)
      .padding(.bottom, 20)
      .padding(.horizontal)
      // binds the visibility state to the sheet builder
      .sheet(isPresented: $isShowingAddKeyboardSheet) {
        AddKeyboardView()
        // disable escape key for closing view to avoid issues with canceling downloads
          .interactiveDismissDisabled(true)
          .frame(minWidth: 800, minHeight: 600)
      }
      
      ScrollView {
        LazyVStack(alignment: .leading, spacing: 8) {
          // the view  for single keyboard packages
          PackageRowView(packages: settings.singleKeyboardPackages, isSingleKeyboardPackage: true, expandedPackageID: $expandedPackageID,
                         idToDelete: $idToDelete, showHelpTab: { url in
            showHelpPage(for: url)})
          
          // the view  for multi keyboard packages
          PackageRowView(packages: settings.multiKeyboardPackages, isSingleKeyboardPackage: false, expandedPackageID: $expandedPackageID,
                         idToDelete: $idToDelete, showHelpTab: { url in
            showHelpPage(for: url)})
        }
      }
      // initialize the set of known packages
      .onAppear {
        knownPackageIDs = Set(allPackageIDs)
      }
      .onChange(of: allPackageIDs) { newIDs in
        if !knownPackageIDs.isEmpty,
           let newID = newIDs.first(where: { !knownPackageIDs.contains($0) }) {
          withAnimation(.easeInOut(duration: 0.25)) {
            expandedPackageID = newID
          }
        }
        knownPackageIDs = Set(newIDs)
      }
      .clipShape(RoundedRectangle(cornerRadius: 8))
      // confirmation dialog for deleting a package
      .confirmationDialog(
        "Are you sure you want to delete the Keyman package '\(packageNameToDelete)'?",
        isPresented: Binding(
          get: { idToDelete != nil },
          set: { if !$0 { idToDelete = nil } }
        ),
        titleVisibility: .visible
      ) {
        Button("Delete", role: .destructive) {
          if let uuid = idToDelete {
            Logger.app.info("deleting package.id: \(uuid)")
            LogUtil.infoBreadcrumb("deleting package.id: \(uuid)", category: .app)
            
            withAnimation(.easeInOut(duration: 0.3)) {
              expandedPackageID = nil
              settings.removeInstalledPackage(with: uuid)
            }
          }
          idToDelete = nil // dismiss safely
        }
        
        Button("Cancel", role: .cancel) {
          idToDelete = nil
        }
      }
      
      // drag and drop
      
      // highlight border with accent color when hovering over view
      .overlay(RoundedRectangle(cornerRadius: 10).stroke(Color.accentColor, lineWidth: 2).opacity(isHovering ? 1 : 0))
      .animation(.easeInOut(duration: 0.2), value: isHovering)
      // accepts URL drops
      .dropDestination(for: URL.self) { urls, _ in
        // reject drop if it is more than one file
        guard let droppedFileUrl = urls.first, urls.count < 2 else {
          let error = DropKmpError.exceededFileDropLimit
          self.alertMessage = error.localizedDescription
          self.isShowingDropKmpAlert = true
          return false // the drop failed
        }
        return beginKmpInstall(url: droppedFileUrl)
      } isTargeted: { hovering in
        isHovering = hovering
      }
      
      // alert to indicate failed package installation
      
      .alert("Package Installation Failed", isPresented: $isShowingDropKmpAlert) {
        Button("OK", role: .cancel) { }
      } message: {
        Text(alertMessage)
      }
      
      // package installation confirmation, displays readme contents for package
      
      .sheet(item: $packageInstallHelper) { helper in
        PackageConfirmationView(installHelper: helper) { accepted in
          
          // close PackageConfirmationView sheet before updating list
          packageInstallHelper = nil
          
          if accepted {
            Logger.app.info("installing validated package: \(helper.packageName ?? "unknown package", privacy: .public)")
            LogUtil.infoBreadcrumb("installing validated package: \(helper.packageName ?? "unknown package")", category: .app)
            do {
              try settings.installPackage()
            } catch {
              self.alertMessage = error.localizedDescription
              self.isShowingDropKmpAlert = true
              Logger.app.error("failed to install package: \(helper.packageName ?? "unknown package", privacy: .public), error: \(error as NSError, privacy: .public)")
              LogUtil.errorBreadcrumb("failed to install package: \(helper.packageName ?? "unknown package"), error: \(error)", category: .app)
            }
          } else {
            settings.userCanceledPackageInstallation()
          }
        }
        // disable escape key for closing view to avoid issues with canceling downloads
        .interactiveDismissDisabled(true)
      }
    }
    .padding([.leading, .trailing, .bottom])
  }
  
  @ViewBuilder
  private var helpPage: some View {
    VStack(spacing: 0) {
      HStack(spacing: 12) {
        Button { helpNavigator.goBack() } label: { Image(systemName: "chevron.left") }
          .disabled(!helpNavigator.canGoBack).help("Back")
          .keyboardShortcut("[", modifiers: .command)
        Button { helpNavigator.goForward() } label: { Image(systemName: "chevron.right") }
          .disabled(!helpNavigator.canGoForward).help("Forward")
          .keyboardShortcut("]", modifiers: .command)
        Button { helpNavigator.goHome() } label: { Image(systemName: "house") }
          .help("Home")

        Spacer()

        Button("Done") {
          selectedPage = .keyboards
          packageSelectedForHelpUrl = nil
          helpNavigator.homeUrl = nil
        }
        .help("Return to Keyboards")
        .keyboardShortcut(.defaultAction)
      }
      .padding(.bottom, 12)
   
      if let url = packageSelectedForHelpUrl {
        PackageContentWebView(packageFileUrl: url, navigator: helpNavigator)
          .id(url)
      } else {
        Text("Help not available.").font(.title)
        Spacer()
      }
    }
    .padding()
  }
}

#Preview {
  let settings = SettingsContainer()
  MainConfigView()
    .environmentObject(settings)
}
