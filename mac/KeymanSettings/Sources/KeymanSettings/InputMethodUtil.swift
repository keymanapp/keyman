/*
 * Keyman is copyright (C) SIL Global. MIT License.
 *
 * Created by Shawn Schantz on 2026-05-11
 *
 * Stateless utility for enabling, selecting, killing, requesting Accessibility permission
 * and getting information about the Keyman input method and for selecting another input source
 */

import Foundation
import Carbon.HIToolbox
import AppKit
import OSLog

public enum KeymanVersionCheckError: Error {
  case inputMethodNotFound
  case versionNotFound
}

public enum KeymanInvocationError: Error {
  case inputMethodNotFound
  case inputMethodCouldNotBeInvoked
}

public let kAccessibilityPermissionGrantedMessage = "granted"

public class InputMethodUtil {
  public static let keymanBundleId = "keyman.inputmethod.Keyman"
  public static let groupId = "group.com.keyman"
  
  public static let keymanDomain = "keyman.com"
  public static let keymanHelpDomain = "help.keyman.com"
  public static let keymanApiDomain = "api.keyman.com"
  public static let keymanInputMethodApplicationName = "Keyman.app"

  // only initialized after message is received from input method
  public var accessibilityPermissionGranted: Bool? = nil
  fileprivate let pathUtil: KeymanPaths
  fileprivate var observer: NSObjectProtocol?

  let kMigrateCommand = "migrate"
  let kAccessCommand = "access"
  let kCheckCommand = "check"
  let kMigrateAndCheckCommand = "migrateandcheck"

  public init() throws {
    try self.pathUtil = KeymanPaths()
  }
  
  /**
   * true if the Keyman input method exists at `~/Library/Input Methods`
   */
  public func keymanInputMethodExists()  -> Bool {
    guard let inputMethodUrl = pathUtil.buildInputMethodPathUrl(fileName: InputMethodUtil.keymanInputMethodApplicationName) else {
      Logger.setup.error("Keyman input method not found, failed to create input method url")
      return false
    }
    
    let keymanExists = FileManager.default.fileExists(atPath: inputMethodUrl.path(percentEncoded: false))
    Logger.setup.debug("Keyman input method exists at \(inputMethodUrl.path(percentEncoded: false), privacy: .public):  \(keymanExists)")
    return keymanExists
  }
  
  /**
   * Returns version number string of Keyman input method
   */
  public func getKeymanInputMethodVersion() throws -> String {
    return try self.appVersionForInputMethod(applicationName: InputMethodUtil.keymanInputMethodApplicationName)
  }
  
  /**
   * Returns true if the Keyman input method is running
   */
  public func isKeymanInputMethodRunning() -> Bool {
    return self.isApplicationRunning(bundleId: InputMethodUtil.keymanBundleId)
  }
  
  /**
   * returns true if the specified bundleId is enabled
   */
  @MainActor
  public func isKeymanInputMethodEnabled() -> Bool {
    return self.isInputMethodEnabled(bundleId: InputMethodUtil.keymanBundleId)
  }
  
  /**
   * attempts to register the Keyman input method and returns true if successful
   * a newly installed input method must be registered before enabling
   */
  @MainActor
  public func registerKeymanInputMethod() -> Bool {
    return self.registerInputMethod(bundleId: InputMethodUtil.keymanBundleId)
  }
  
  /**
   * attempts to enable the Keyman input method and returns true if successful
   */
  @MainActor
  public func enableKeymanInputMethod() -> Bool {
    return self.enableInputMethod(bundleId: InputMethodUtil.keymanBundleId)
  }
  
  /**
   * attempts to select the Keyman input method and returns true if successful
   */
  @MainActor
  public func selectKeymanInputMethod() -> Bool {
    return self.selectInputSource(inputSourceId: InputMethodUtil.keymanBundleId)
  }
  
  /**
   * attempts to disable the Keyman input method and returns true if successful
   */
  @MainActor
  public func disableKeymanInputMethod() -> Bool {
    return self.disableInputMethod(bundleId: InputMethodUtil.keymanBundleId)
  }
  
  /**
   * Kill Keyman -- only permitted when running oustide sandbox
   */
  public func killKeymanInputMethod() -> Bool {
    return killApplication(bundleId: InputMethodUtil.keymanBundleId)
  }
  
  /**
   * Returns version number string for the specifed app located at `~/Library/Input Methods`
   */
  func appVersionForInputMethod(applicationName: String) throws -> String {
    guard let location = pathUtil.buildInputMethodPathUrl(fileName: applicationName) else {
      throw KeymanVersionCheckError.inputMethodNotFound
    }
    
    guard let keymanBundle = Bundle(url: location) else {
      throw KeymanVersionCheckError.inputMethodNotFound
    }
    
    guard let infoDictionary = keymanBundle.infoDictionary else {
      throw KeymanVersionCheckError.versionNotFound
    }
    
    guard let appVersionString = infoDictionary["CFBundleShortVersionString"] as? String else {
      throw KeymanVersionCheckError.versionNotFound
    }

    return appVersionString
  }
  
  /**
   * returns true if the application with the specified bundleId is running
   */
  func isApplicationRunning(bundleId: String) -> Bool {
    return !NSRunningApplication.runningApplications(withBundleIdentifier: bundleId).isEmpty
  }
  
  /**
   * launch the specified input method
   */
  func runInputMethod(inputMethodName: String) -> Bool {
    if let inputMethodUrl = pathUtil.buildInputMethodPathUrl(fileName: inputMethodName) {
      return NSWorkspace.shared.open(inputMethodUrl)
    } else {
      return false
    }
  }
  
  public func invokeKeymanInputMethodMigration() -> Bool {
    Logger.setup.log("invokeKeymanInputMethodMigration()")
    return self.invokeKeymanInputMethodAsSubProcess(argument: kMigrateCommand) == 0
  }
  
  /**
   * Calls Keyman input method to request accessibility permission.
   * The call varies based on whether Keyman is running or not.
   *
   * If the input method is running, then send a notification to the input method
   * to request access.
   * 
   * If the input method is not running, invoke the input method as a separate process
   * with a special argument that causes it to run, request access and exit.
   */

  public func invokeKeymanInputMethodRequestAccess() -> Bool {
    var success = false
    
    Logger.setup.info("invokeKeymanInputMethodRequestAccess()")
    LogUtil.infoBreadcrumb("invokeKeymanInputMethodRequestAccess()", category: .setup)
    
    // terminate System Settings if it is open so that it does not block navigation to new location
    self.terminateSettingsApp()

    do {
      if self.isKeymanInputMethodRunning() {
        // Keyman is running, send notification to input method
        Logger.setup.debug("invokeKeymanInputMethodRequestAccess(), calling sendAccessibilityRequest()")
        self.sendAccessibilityRequest()
      } else {
        // Keyman is not running, launch input method and request accessibility with specific command line argument
        Logger.setup.debug("invokeKeymanInputMethodRequestAccess(), calling launchKeymanInputMethodAsSeparateProcess()")
        try self.launchKeymanInputMethodAsSeparateProcess(argument: kAccessCommand)
      }
        
      success = true
    } catch {
      Logger.setup.error("error requesting Accessibility from input method: \(error as NSError, privacy: .public)")
      LogUtil.errorBreadcrumb("error requesting Accessibility from input method: \(error as NSError)", category: .setup)
    }
    
    return success
  }
  
  /**
   * Calls Keyman input method to check whether it has accessibility permission granted.
   * The call varies based on whether Keyman is running or not.
   *
   * If the input method is not running, then invoke it as a separate process with a special argument
   * so that it runs, checks the access, sends a notification and exits.
   *
   * If the input method is running, then do not kill it unless `forceRestart` flag is set to true.
   * Instead send a notification to instruct it to make the check and respond.
   *
   * If the input method is running and `forceRestart` is true, then kill Keyman and invoke it
   * as a separate process. This is needed when a user is in the middle of an install or repair.
   *
   * The actual result is not returned from Keyman.
   * After this function is called, listen to the `DistributedNotificationCenter` for the notification named
   * `accessibilityStateResponse`
   * It contains a message with a value of `granted` or `not-granted`
   */
  func invokeKeymanInputMethodCheckAccess(forceInputMethodRestart forceRestart: Bool) throws {
    Logger.setup.info("invokeKeymanInputMethodCheckAccess()")
    LogUtil.infoBreadcrumb("invokeKeymanInputMethodCheckAccess()", category: .setup)
    
    var keymanIsRunning = self.isKeymanInputMethodRunning()
    
    if keymanIsRunning, forceRestart {
      // kill Keyman so that it refreshes its accessibility state
      _ = self.killKeymanInputMethod()
      keymanIsRunning = false
      Logger.setup.debug("invokeKeymanInputMethodCheckAccess(), killed Keyman")
    }
    
    if keymanIsRunning {
      // Keyman is running: check accessibility by sending distributed notification
      Logger.setup.debug("invokeKeymanInputMethodCheckAccess(), calling sendAccessibilityCheckRequest()")
      self.sendAccessibilityCheckRequest()
    } else {
      // Keyman is not running, launch and check accessibility with specific command line argument
      Logger.setup.debug("invokeKeymanInputMethodCheckAccess(), calling launchKeymanInputMethodAsSeparateProcess()")
      try self.launchKeymanInputMethodAsSeparateProcess(argument: kCheckCommand)
    }
  }

  /**
   * Send a distributed notification to the input method to do two things:
   * 1. migrate data if necessary
   * 2. check the state of Accessibility permission
   * If Keyman is running then kill it and invoke Keyman as separate process.
   * However, Keyman should never be running because we only migrate data when the
   * config app is invoked from the installer and the installer also kills the input method.
   */
  func invokeKeymanInputMethodCheckAccessWithMigration() throws {
    Logger.setup.info("invokeKeymanInputMethodCheckAccessWithMigration()")
    LogUtil.infoBreadcrumb("invokeKeymanInputMethodCheckAccessWithMigration()", category: .setup)
    
    if self.isKeymanInputMethodRunning() {
      _ = self.killKeymanInputMethod()
      Logger.setup.debug("invokeKeymanInputMethodCheckAccessWithMigration(), killed Keyman")
    }
    
    // Keyman is not running, launch to check accessibility and migrate data with specific command line argument
    Logger.setup.debug("invokeKeymanInputMethodCheckAccessWithMigration(), calling launchKeymanInputMethodAsSeparateProcess()")
    try self.launchKeymanInputMethodAsSeparateProcess(argument: kMigrateAndCheckCommand)
  }

  /**
   * Send a distributed notification to check the state of Accessibility permission.
   */
  func sendAccessibilityCheckRequest() {
    DistributedNotificationCenter.default().postNotificationName (
      .accessibilityCheckRequest,
      object: nil,
      userInfo: nil,
      deliverImmediately: true
    )
  }

  /**
   * Send a distributed notification to request Accessibility permission.
   */
  func sendAccessibilityRequest() {
    DistributedNotificationCenter.default().postNotificationName (
      .accessibilityRequest,
      object: nil,
      userInfo: nil,
      deliverImmediately: true
    )
  }

  /**
   * build the URL to the executable inside the Keyman Input Method
   */
  private func buildKeymanBinaryUrl() -> URL? {
    return self.pathUtil.buildInputMethodBinaryUrl(fileName: InputMethodUtil.keymanInputMethodApplicationName)
  }

  /**
   * run Keyman as a subprocess with the specifed argument and return the result
   */
  func invokeKeymanInputMethodAsSubProcess(argument: String) -> Int {
    var result = -1
    let process = Process()
    if let executableUrl = self.buildKeymanBinaryUrl() {
      process.executableURL = executableUrl
      Logger.setup.info("invoking Keyman at: \(String(describing: process.executableURL?.cleanUrlPath()), privacy: .public)")
      LogUtil.infoBreadcrumb("invoking Keyman at: \(String(describing: process.executableURL?.cleanUrlPath()))", category: .setup)
      process.arguments = [argument]
    }
    
    var currentEnv = ProcessInfo.processInfo.environment

    currentEnv["__CFBundleIdentifier"] = InputMethodUtil.keymanBundleId // set bundle ID to that of the Keyman input method
    process.environment = currentEnv
    
    do {
      try process.run() // start Keyman
      process.waitUntilExit() // wait for it to finish
      result = Int(process.terminationStatus)
    } catch {
      Logger.setup.error("Failed to run process: \(error as NSError, privacy: .public)")
      LogUtil.errorBreadcrumb("Failed to run process: \(error as NSError)", category: .setup)
    }
    
    return result
  }
  
  /**
   * launches the Keyman input method as an independent process with the specifed argument
   */
  func launchKeymanInputMethodAsSeparateProcess(argument: String = "") throws {
    Logger.setup.debug("Keyman launched as separate process with argument: \(argument, privacy: .public)")

    guard let inputMethodUrl = pathUtil.buildInputMethodPathUrl(fileName: InputMethodUtil.keymanInputMethodApplicationName) else {
      Logger.setup.error("launchKeymanInputMethodIndependently, failed to create input method url")
      LogUtil.errorBreadcrumb("launchKeymanInputMethodIndependently, failed to create input method url", category: .setup)
      throw KeymanInvocationError.inputMethodNotFound
    }

    let openConfig = NSWorkspace.OpenConfiguration()
    if !argument.isEmpty {
      openConfig.arguments = [argument]
    }
    openConfig.addsToRecentItems = false
    openConfig.activates = false
    // force a standalone instance in case Keyman is already active
    openConfig.createsNewApplicationInstance = true
    // do not use another binary if this one cannot be launched
    openConfig.allowsRunningApplicationSubstitution = false
    
    NSWorkspace.shared.openApplication(at: inputMethodUrl, configuration: openConfig) { (runningApp, error) in
      if let error = error {
        Logger.setup.error("Could not launch Keyman input method at \(inputMethodUrl.cleanUrlPath()), due to error: \(error as NSError, privacy: .public)")
        LogUtil.errorBreadcrumb("Could not launch Keyman input method at \(inputMethodUrl.cleanUrlPath()), due to error: \(error as NSError)", category: .setup)
      }
    }
  }
  
  /**
   * Calls Keyman input method to check whether it has accessibility permission granted.
   * Receives response as distributed notification named `accessibilityStateResponse`
   */
  public func doAsyncAccessibilityCheck(forceInputMethodRestart forceRestart: Bool) {
    do {
      try self.invokeKeymanInputMethodCheckAccess(forceInputMethodRestart: forceRestart)
    } catch {
      Logger.setup.error("invoking Keyman failed: \(error as NSError, privacy: .public)")
      LogUtil.errorBreadcrumb("invoking Keyman failed: \(error as NSError)", category: .setup)
    }
    
    let timeStyle = Date.FormatStyle()
      .hour(.twoDigits(amPM: Date.FormatStyle.Symbol.Hour.AMPMStyle.abbreviated))
      .minute(.twoDigits)
      .second(.twoDigits)
      .secondFraction(.fractional(3))
    Logger.setup.log("doAsyncAccessibilityCheck, listening across process boundaries, time: \(Date().formatted(timeStyle), privacy: .public)")
  }
  
  /**
   * Only including for a new installation invoked from the installer.
   * Calls Keyman input method to check whether it has accessibility permission granted
   * while also instructing the input method to migrate data.
   * Receives response as distributed notification named `accessibilityStateResponse`
   */
  public func doAsyncAccessibilityCheckWithMigration() {
    do {
      try self.invokeKeymanInputMethodCheckAccessWithMigration()
    } catch {
      Logger.setup.error("invoking Keyman failed: \(error as NSError, privacy: .public)")
      LogUtil.errorBreadcrumb("invoking Keyman failed: \(error as NSError)", category: .setup)
    }
    
    let timeStyle = Date.FormatStyle()
      .hour(.twoDigits(amPM: Date.FormatStyle.Symbol.Hour.AMPMStyle.abbreviated))
      .minute(.twoDigits)
      .second(.twoDigits)
      .secondFraction(.fractional(3))
    Logger.setup.log("doAsyncAccessibilityCheckWithMigration, listening across process boundaries, time: \(Date().formatted(timeStyle), privacy: .public)")
  }

  /**
   * Kill the application with the specified bundle ID.
   * This is only permitted when running outside a sandbox.
   */
  func killApplication(bundleId: String) -> Bool {
    let runningApps = NSRunningApplication.runningApplications(withBundleIdentifier: bundleId)
    var didTerminate = false
    
    Logger.setup.debug("Running app count for \(bundleId, privacy: .public) = \(runningApps.count)")
    if let runningApp = runningApps.first {
      let processId = runningApp.processIdentifier
      didTerminate = runningApp.forceTerminate()
      Logger.setup.log("process \(processId) for \(bundleId, privacy: .public) was terminated: \(didTerminate)")
    }
    
    return didTerminate
  }
  
  /**
   * returns the TISInputSource for the specified bundleId
   */
  func getKeymanInputSource() -> TISInputSource? {
    return self.getInputSource(bundleId: InputMethodUtil.keymanBundleId)
  }
  
  /**
   * returns the TISInputSource for the specified bundleId
   */
  func getInputSource(bundleId: String) -> TISInputSource? {
    let properties: [String: Any] = [
      kTISPropertyBundleID as String: bundleId
    ]
    let inputSourceList = TISCreateInputSourceList(properties as CFDictionary, true)
    guard let sources = inputSourceList?.takeRetainedValue() as? [TISInputSource],
          let targetSource = sources.first else {
      Logger.setup.error("Could not find the specified input source with bundleID: \(bundleId, privacy: .public)")
      LogUtil.errorBreadcrumb("Could not find the specified input source with bundleID: \(bundleId)", category: .setup)
      return(nil)
    }
    
    return targetSource
  }
  
  func logEnabledInputSourceList() {
    if let enabledList = CFPreferencesCopyAppValue(
        "AppleEnabledInputSources" as CFString,
        "com.apple.HIToolbox" as CFString
    ) as? [[String: Any]] {
      Logger.setup.debug("list of enabled input sources from HIToolbox: \(enabledList, privacy: .public)")
    }
  }

  @MainActor
  func logKeymanIncludedInInputSourceList() {
    Logger.setup.debug("Keyman input source is contained in list of enabled input sources: \(self.isInputSourceEnabled(sourceID: InputMethodUtil.keymanBundleId))")
  }
  
  func isInputSourceEnabled(sourceID: String) -> Bool {
    // Filter specifically by the Input Source ID
    let filter = [
      kTISPropertyBundleID as String: sourceID
    ] as CFDictionary
    
    // Passing `false` for `includeAllInstalled` returns ONLY enabled sources
    guard let list = TISCreateInputSourceList(filter, false)?.takeRetainedValue() as? [TISInputSource] else {
      return false
    }
    
    Logger.setup.debug("isInputSourceEnabled list: \(list, privacy: .public)")
    
    return !list.isEmpty
  }

  /**
   * returns true if the input method with the specified bundleId is enabled
   */
  @MainActor
  func isInputMethodEnabled(bundleId: String) -> Bool {
    var enabled = false

    Logger.setup.debug("entered isInputMethodEnabled")
    self.logKeymanIncludedInInputSourceList()

    if let inputSource = self.getInputSource(bundleId: bundleId) {
      let enabledValue = TISGetInputSourceProperty(inputSource, kTISPropertyInputSourceIsEnabled)
      if let cfType = enabledValue {
        // Bridge the CFTypeRef to an Unmanaged<AnyObject> and then to a Swift String
        if let inputMethodEnabled = Unmanaged<AnyObject>.fromOpaque(cfType).takeUnretainedValue() as? Bool {
          enabled = inputMethodEnabled
          Logger.setup.info("isInputMethodEnabled: \(enabled)")
          LogUtil.infoBreadcrumb("isInputMethodEnabled: \(enabled)", category: .setup)
        } else {
          Logger.setup.error("Could not read retrieved enabled property for bundleId: \(bundleId, privacy: .public)")
          LogUtil.errorBreadcrumb("Could not read retrieved enabled property for bundleId: \(bundleId)", category: .setup)
        }
      } else {
        Logger.setup.error("Failed to get enabled property for bundleId: \(bundleId, privacy: .public)")
      }
    } else {
      Logger.setup.error("Failed to get input source for bundleId: \(bundleId, privacy: .public)")
      LogUtil.errorBreadcrumb("Failed to get input source for bundleId: \(bundleId)", category: .setup)
    }

    self.logKeymanIncludedInInputSourceList()
    return enabled
  }
  
  /**
   * register the newly installed input method with the specified bundleId
   * this will allow a `TISInputSourceRef` to be obtained to access the input source
   */
  @MainActor
  func registerInputMethod(bundleId: String) -> Bool {
    var success = false
    
    guard let inputMethodUrl = pathUtil.buildInputMethodPathUrl(fileName: InputMethodUtil.keymanInputMethodApplicationName) else {
      Logger.setup.error("registerInputMethod, failed to create input method url for bundleId: \(bundleId, privacy: .public)")
      LogUtil.errorBreadcrumb("registerInputMethod, failed to create input method url for bundleId: \(bundleId)", category: .setup)
      return false
    }
    let cfUrl = inputMethodUrl as CFURL
    
    let result = TISRegisterInputSource(cfUrl)
    success = result == noErr
    
    if (success) {
      Logger.setup.log("registerInputMethod for bundle ID '\(bundleId, privacy: .public)': success")
    } else {
      Logger.setup.error("registerInputMethod for bundle ID '\(bundleId, privacy: .public)' failed, result = \(result)")
      LogUtil.errorBreadcrumb("registerInputMethod for bundle ID '\(bundleId)' failed, result = \(result)", category: .setup)
    }
    
    return success
  }
  
  /**
   * attempts to enable the input method with the specified bundleId, returns true if successful
   */
  @MainActor
  func enableInputMethod(bundleId: String) -> Bool {
    // terminate System Settings if it is currently running so it does not block navigating to input sources
    self.terminateSettingsApp()
    
    let settingsBundleID = "com.apple.systempreferences"
    let runningSettings = NSRunningApplication.runningApplications(withBundleIdentifier: settingsBundleID)
    
    // give Settings a short delay to fully exit before launching the deep link.
    let delay: TimeInterval = runningSettings.isEmpty ? 0.0 : 0.4
    DispatchQueue.main.asyncAfter(deadline: .now() + delay) {
      var success = false
      if let inputSource = self.getInputSource(bundleId: bundleId) {
        let result = TISEnableInputSource(inputSource)
        success = result == noErr
        if (success) {
          Logger.setup.log("enableInputMethod for bundle ID '\(bundleId, privacy: .public)': success")
        } else {
          Logger.setup.error("enableInputMethod for bundle ID '\(bundleId, privacy: .public)' failed, result = \(result)")
          LogUtil.errorBreadcrumb("enableInputMethod for bundle ID '\(bundleId)' failed, result = \(result)", category: .setup)
        }
      }
      
      // if enable fails, then open System Settings so the user can enable Keyman
      if !success {
        if let url = URL(string: "x-apple.systempreferences:com.apple.Keyboard-Settings.extension?InputSources") {
          NSWorkspace.shared.open(url)
        }
      }
    }
    
    return true
  }
  
  /**
   * attempts to disable the input method with the specified bundleId, returns true if successful
   */
  @MainActor
  func disableInputMethod(bundleId: String) -> Bool {
    var success = false
    if let inputSource = self.getInputSource(bundleId: bundleId) {
      let result = TISDisableInputSource(inputSource)
      success = result == noErr
      if (success) {
        Logger.setup.log("disableInputMethod for bundle ID '\(bundleId, privacy: .public)': success")
      } else {
        Logger.setup.error("disableInputMethod for bundle ID '\(bundleId, privacy: .public)' failed, result = \(result)")
        LogUtil.errorBreadcrumb("disableInputMethod for bundle ID '\(bundleId)' failed, result = \(result)", category: .setup)
        return false
      }
    }
    
    guard let inputMethodUrl = pathUtil.buildInputMethodPathUrl(fileName: InputMethodUtil.keymanInputMethodApplicationName) else {
      Logger.setup.error("disableInputMethod failed, cannot get URL for input method")
      return false
    }
    
    // unregister from Launch Services so the input method disappears from the "+ Add Input Source" picker
    let lsregisterPath = "/System/Library/Frameworks/CoreServices.framework/Frameworks/LaunchServices.framework/Support/lsregister"
    if FileManager.default.fileExists(atPath: lsregisterPath) {
      let process = Process()
      process.executableURL = URL(fileURLWithPath: lsregisterPath)
      process.arguments = ["-u", inputMethodUrl.path]
      process.standardOutput = FileHandle.nullDevice
      process.standardError = FileHandle.nullDevice
      try? process.run()
      process.waitUntilExit()
    } else {
      Logger.setup.error("disableInputMethod, could not find LaunchServices lsregister")
    }
    
    return success
  }
  
  /**
   * deletes the Keyman input method
   */
  public func deleteKeymanInputMethod() {
    let fileManager = FileManager.default
    if let keymanFile = self.pathUtil.buildInputMethodPathUrl(fileName: InputMethodUtil.keymanInputMethodApplicationName) {
      do {
        try fileManager.removeItem(at: keymanFile)
        print("Successfully deleted Keyman.app")
      } catch {
        print("Error deleting Keyman.app: \(error)")
      }
    } else {
      print("Keyman.app not found")
    }
  }
  
  /**
   * select the input source with the specified input source id and return true if successful
   */
  @MainActor
  public func selectInputSource(inputSourceId: String) -> Bool {
    let properties: [String: Any] = [
      kTISPropertyBundleID as String: inputSourceId
    ]
    let inputSourceList = TISCreateInputSourceList(properties as CFDictionary, false)
    guard let sources = inputSourceList?.takeRetainedValue() as? [TISInputSource],
          let targetSource = sources.first else {
      Logger.setup.error("Error: Could not find the input source '\(inputSourceId, privacy: .public)'.")
      LogUtil.errorBreadcrumb("Error: Could not find the input source '\(inputSourceId)", category: .setup)
      return false
    }
    
    let result = TISSelectInputSource(targetSource)
    if result != noErr {
      Logger.setup.error("Error selecting input source '\(inputSourceId, privacy: .public)'.")
      LogUtil.errorBreadcrumb("Error selecting input source '\(inputSourceId)", category: .setup)
     return false
    } else {
      Logger.setup.log("Successfully selected input source '\(inputSourceId, privacy: .public)'.")
      return true
    }
  }
  
  /**
   * Open System Settings to the provided location but kill the Settings app first
   * in case it is open to a location that will block it from navigating where we specify.
   * Wait to make sure it is terminated before opening URL.
   */
  public func openSystemSettingsPaneReliably(urlString: String) {
    guard let url = URL(string: urlString) else { return }
    
    let bundleID = "com.apple.systempreferences"
    let runningInstances = NSRunningApplication.runningApplications(withBundleIdentifier: bundleID)
    
    guard let settingsApp = runningInstances.first else {
      // Not running—open directly
      NSWorkspace.shared.open(url)
      return
    }
    
    self.terminateSettingsApp()
    
    // Wait briefly for termination to finish before relaunching
    DispatchQueue.global(qos: .userInitiated).async {
      let deadline = Date().addingTimeInterval(2.0)
      while !settingsApp.isTerminated && Date() < deadline {
        Thread.sleep(forTimeInterval: 0.05)
      }
      
      DispatchQueue.main.async {
        NSWorkspace.shared.open(url)
      }
    }
  }
  
  /**
   * Returns true if the System Settings app is already open
   */
  public func isSystemSettingsOpen() -> Bool {
      NSWorkspace.shared.runningApplications.contains {
          $0.bundleIdentifier == "com.apple.systempreferences"
      }
  }

  /**
   * Open the System Settings to the Accessibility pane.
   * In macOS 27 Golden Gate, this pane is renamed from Accessibility to 'Device Control and Data Access'
   * This is only safe to call when we know System Settings is closed before executing.
   */
  public func openSystemSettingsAccessibility() {
    guard let url = URL(string: "x-apple.systempreferences:com.apple.settings.PrivacySecurity.extension?Privacy_Accessibility") else { return }
    NSWorkspace.shared.open(url)
  }
  
  /**
   * Kill the System Settings app if it is running
   */
  private func terminateSettingsApp() {
    let bundleID = "com.apple.systempreferences"
    let runningInstances = NSRunningApplication.runningApplications(withBundleIdentifier: bundleID)
    
    guard let settingsApp = runningInstances.first else {
      // settings app is not open
      return
    }
    
    // request graceful termination but fall back to forceTerminate if needed
    if !settingsApp.terminate() {
      settingsApp.forceTerminate()
    }
  }
}
