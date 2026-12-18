/*
 * Keyman is copyright (C) SIL Global. MIT License.
 *
 * Created by Shawn Schantz on 2026-02-24
 *
 * Manages the steps for completing the installation of the Keyman input method
 *
 */
import SwiftUI
import Combine
import KeymanSettings
import Carbon
import OSLog
import ApplicationServices
import AppKit

// in-app notifications sent
public extension Notification.Name {
  static let startNewInstallation = Notification.Name("start.new.installation")
  static let startInstallationRepair = Notification.Name("start.installation.repair")
  static let installationRepairStarted = Notification.Name("installation.repair.started")
  static let accessibilityGranted = Notification.Name("installation.accessibility.granted")
  static let accessibilityNotGranted = Notification.Name("installation.accessibility.not.granted")
  static let checkAccessibilitySuccess = Notification.Name("accessibility.success")
  static let checkAccessibilityFailure = Notification.Name("accessibility.failure")
  static let inputMethodEnabled = Notification.Name("input.method.enabled")
}

enum UninstallState: String, CaseIterable, Identifiable {
  case idle
  case permissionDenied
  case permissionDeniedPreviously
  case canceled
  case complete
  case dismissed

  var id: Self { self }
  
  var label: LocalizedStringKey {
    switch self {
    case .idle:
      return ""
    case .permissionDenied:
      return "Permission to uninstall denied"
    case .permissionDeniedPreviously:
      return "Permission to uninstall denied"
    case .canceled:
      return "Uninstall canceled"
    case .complete:
      return "Uninstall complete"
    case .dismissed:
      return ""
    }
  }
}

private let installationArgument = "installation"

@MainActor // run on the main actor since data is published directly to the UI
public class InstallationContainer : ObservableObject {
  // should the installation window be displayed
  @Published var installInProgress: Bool = false
  // should the installation window be displayed with error
  @Published var invalidInputMethod: Bool = false
  
  // have made request to enable input method
  @Published var awaitingInputMethodEnabledConfirmation: Bool
  
  // the current state of uninstallation
  @Published var uninstallState: UninstallState
  // set when uninstall is happening, used to enabled buttons
  @Published private(set) var uninstallInProgress = false
  
  public var installationPhase: InstallationPhase {
    return self.installationCheck.installationPhase
  }
  
  var installationState: InstallationState? {
    return self.installationCheck.installationState
  }

  fileprivate let installationCheck: InstallationCheck
  fileprivate let packageRepository: PackageRepo
  fileprivate let defaultsRepository: DefaultsRepo
  fileprivate let inputMethodUtil: InputMethodUtil
  
  public init() {
    let isLaunchedByInstaller = InstallationContainer.isLaunchedByInstaller()
 
    // create the package repository, gaining access to the app group container directory
    do {
      try self.packageRepository = PackageRepository()
      Logger.app.log("Found documents group container")
    } catch KeymanPathError.groupContainerNotFound {
      Logger.app.error("Document group container not found")
      fatalError("Document group container not found.")
    } catch {
      Logger.app.error("Unable to access documents in group container, error \(error as NSError, privacy: .public)")
      fatalError("Unable to access documents in group container.")
    }

    let defaultsRepo: DefaultsRepository
    // create the defaults repository, gaining access to the app group UserDefaults
    do {
      defaultsRepo = try DefaultsRepository(suiteName: InputMethodUtil.groupId)
      Logger.app.log("found group container")
    } catch UserDefaultsError.unknownSuite {
      Logger.app.error("group container not found: \(UserDefaultsError.unknownSuite)")
      fatalError("Group container not found.")
    } catch {
      Logger.app.error("unable to access settings in group container: \(error as NSError, privacy: .public)")
      fatalError("Unable to access settings in group container.")
    }
    
    self.defaultsRepository = defaultsRepo

    do {
      try inputMethodUtil = InputMethodUtil()
    } catch {
      fatalError("Unable to access group container path for InputMethodUtil: \(error.localizedDescription).")
    }

    self.installationCheck = InstallationCheck(defaultsRepo: defaultsRepo, inputMethodUtil: inputMethodUtil, isLaunchedByInstaller: isLaunchedByInstaller)
    
    let installationPhase = self.installationCheck.installationPhase
    Logger.app.log("installation phase at init: \(installationPhase.rawValue)")
    
    if (installationPhase == .inputMethodMissing || installationPhase == .inputMethodOutdated) {
      self.invalidInputMethod = true
    }
    self.installInProgress = installationPhase.isActiveInstallation

    self.uninstallState = .idle

    self.awaitingInputMethodEnabledConfirmation = false
    
    // if the request to enable the input method has been sent and we are still awaiting confirmation
    // set this publish boolean so we can bind to it from the SwiftUI and enable controls appropriately
    let awaitingEnabledConfirmation = self.currentTask()?.taskType == .confirmEnabled
    
    // If we are already awaiting confirmation, then it may be because the app was restarted during
    // the installation process. Check whether the input method is now enabled.
    if awaitingEnabledConfirmation {
      self.awaitingInputMethodEnabledConfirmation = true
      
      if self.confirmInputMethodEnabled() {
        self.awaitingInputMethodEnabledConfirmation = false
      }
    }
    
    //
    self.registerObservers()

    // If we can now confirm that the user restarted (the final task), then the installation
    // will be complete and there is no need to evaluate the state.
    // Otherwise, evaluate the installation to prepare for a new installation or check for repairs.
    if self.confirmRestartRequired() {
      self.confirmUserRestarted()
    } else {
      if isLaunchedByInstaller {
        self.executeNewInstall()
      } else if self.installationCheck.installationPhase == .installationComplete {
        self.startRepairCheck()
      }
    }
  }
  
  static func isLaunchedByInstaller() -> Bool {
    if ProcessInfo.processInfo.arguments.contains(installationArgument) {
      Logger.app.log("setting isLaunchedByInstaller to true")
      return true
    } else {
      Logger.app.debug("installation command line argument not specified")
      return false
    }
  }
  
  /**
   * called immediately after startup when invoked from installer post-install script
   */
  func executeNewInstall() {
    Logger.app.debug("executing new installation...")
    self.installationCheck.startNewInstall()
  }

  /**
   * called immediately after startup when installation was completed prior to launch
   */
  func startRepairCheck() {
    Logger.app.debug("starting repair check...")
    self.installationCheck.startRepairCheck()
  }

  /**
   * register observers to learn of results of InstallationState evaluation
   */
  func registerObservers() {
    Logger.app.debug("InstallationContainer registerObservers")
    
    NotificationCenter.default.addObserver(
      self,
      selector: #selector(self.handleStartNewInstallation(_:)),
      name: NSNotification.Name.startNewInstallation,
      object: nil // Observe notifications from any sender
    )
    NotificationCenter.default.addObserver(
      self,
      selector: #selector(self.handleStartInstallationRepair(_:)),
      name: NSNotification.Name.startInstallationRepair,
      object: nil // Observe notifications from any sender
    )
    NotificationCenter.default.addObserver(
      self,
      selector: #selector(self.handleAccessibilityGranted(_:)),
      name: NSNotification.Name.accessibilityGranted,
      object: nil // Observe notifications from any sender
    )
    NotificationCenter.default.addObserver(
      self,
      selector: #selector(self.handleAccessibilityNotGranted(_:)),
      name: NSNotification.Name.accessibilityNotGranted,
      object: nil // Observe notifications from any sender
    )
    let notificationName = Notification.Name(kTISNotifyEnabledKeyboardInputSourcesChanged as String)
    DistributedNotificationCenter.default().addObserver(
      self,
      selector: #selector(self.handleInputSourcesChanged(_:)),
      name: notificationName,
      object: nil, // Observe notifications from any sender
      suspensionBehavior: .deliverImmediately
    )
  }

  /**
   * called when `NSNotification.Name.startNewInstallation` is received
   */
  @objc func handleStartNewInstallation(_ notification: Notification) {
    Logger.app.debug("handleStartNewInstallation received")

    // the evaluation is done
    self.installationCheck.isEvaluatingNewInstallation = false
  }

  /**
   * called when `NSNotification.Name.startInstallationRepair` is received
   */
  @objc func handleStartInstallationRepair(_ notification: Notification) {
    Logger.app.debug("handleStartInstallationRepair received")
    
    self.installInProgress = true
    
    // notify observers
    NotificationCenter.default.post(name: .installationRepairStarted, object: nil, userInfo: nil)
  }

  /**
   * called when `kTISNotifyEnabledKeyboardInputSourcesChanged` is received
   */
  @objc func handleInputSourcesChanged(_ notification: Notification) {
    Logger.app.debug("handleInputSourcesChanged received message: \(notification, privacy: .public)")

    guard self.installationState != nil else { return }

    let inputSourceState = self.checkInputSources()
    
    if inputSourceState.registered && inputSourceState.enabled {
      // the confirmEnabled task can now be marked as completed
      if let task = self.currentTask() {
        if task.taskType == .confirmEnabled {
          self.updateTaskAsCompleted(taskType: .confirmEnabled)
        }
      }
      
      // notify observers
      NotificationCenter.default.post(name: .inputMethodEnabled, object: nil, userInfo: nil)
    }
  }
  
  /**
   * uses Carbon TextInputSource APIs to examine the input source list and verify
   * whether the Keyman input method is registered and enabled
   */
  public func checkInputSources() -> (registered: Bool, enabled: Bool) {
    var inputSourceState: (registered: Bool, enabled: Bool) = (false, false)
    
    let inputSourceId = InputMethodUtil.keymanBundleId
    let properties = [
        kTISPropertyInputSourceID: inputSourceId as CFString
    ] as CFDictionary

    Logger.app.debug("Checking updated input sources")

    // use includesAllInstalled = true, so we get unregistered input methods
    guard let listRef = TISCreateInputSourceList(properties, true) else {
      Logger.app.error("Unable to fetch input source list.")
      return inputSourceState
    }
    
    let inputSourceList = listRef.takeRetainedValue() as! [TISInputSource]
    
    if (!inputSourceList.isEmpty) {
      guard let source = inputSourceList.first else {
        return inputSourceState
      }

      guard let idPtr = TISGetInputSourceProperty(source, kTISPropertyInputSourceID),
            let enabledPtr = TISGetInputSourceProperty(source, kTISPropertyInputSourceIsEnabled) else {
        return inputSourceState
      }
      
      inputSourceState.registered = true
      
      // Extract the string Identifier and boolean Enablement state
      let sourceID = Unmanaged<CFString>.fromOpaque(idPtr).takeUnretainedValue() as String
      let isEnabled = Unmanaged<CFBoolean>.fromOpaque(enabledPtr).takeUnretainedValue() as! Bool
      
      inputSourceState.enabled = isEnabled
      Logger.app.debug("Source ID: \(sourceID, privacy: .public) | Is Enabled: \(isEnabled)")
    } else {
      Logger.app.debug("Keyman input source not registered in system.")
    }
    
    return inputSourceState
  }

  /**
   * called when `NSNotification.Name.accessibilityGranted` is received
   */
  @objc func handleAccessibilityGranted(_ notification: Notification) {
    guard self.installationState != nil else { return }
    Logger.app.debug("handleAccessibilityGranted received")

    // the confirmAccess task can now be marked as completed
    if let task = self.currentTask() {
      if task.taskType == .confirmAccess {
        self.updateTaskAsCompleted(taskType: .confirmAccess)
      }
    }
    
    NotificationCenter.default.post(name: .checkAccessibilitySuccess, object: nil, userInfo: nil)
  }
  
  /**
   * called when `NSNotification.Name.accessibilityNotGranted` is received
   */
  @objc func handleAccessibilityNotGranted(_ notification: Notification) {
    Logger.app.debug("handleAccessibilityNotGranted received")
    NotificationCenter.default.post(name: .checkAccessibilityFailure, object: nil, userInfo: nil)
  }
  
  /**
   * If the current task is confirmRestart, mark it as complete if the user has restarted their mac.
   */
  func confirmUserRestarted() {
    guard let task = self.currentTask() else { return }
    guard self.installationState != nil else { return }
    
    if task.taskType == .confirmRestart &&  self.checkUserHasRestarted() {
      // the confirmAccess task can now be marked as completed
      self.updateTaskAsCompleted(taskType: .confirmRestart)
    }
  }
  
  /**
   * If the current task is confirmEnabled, mark it as complete if the input method is enabled.
   */
  func confirmInputMethodEnabled() -> Bool {
    var enabled = false
    
    guard let task = self.currentTask() else { return false }
    guard self.installationState != nil else { return false }
    
    if task.taskType == .confirmEnabled &&  self.isKeymanInputMethodEnabled() {
      // the confirmEnabled task can now be marked as completed
      self.updateTaskAsCompleted(taskType: .confirmEnabled)
      enabled = true
    }
    
    return enabled
  }
  
  /**
   * Check whether waiting to confirm that the user restarted.
   */
  func confirmRestartRequired() -> Bool {
    guard let task = self.currentTask() else { return false }
    guard self.installationState != nil else { return false }
    
    return task.taskType == .confirmRestart
  }
  
  /**
   * Returns true if the Accessibility permission has been granted by the user for the Keyman input method.
   * This is an optional return value because it is only set in response to a call to `checkAccessibilityPermissionGranted`
   * and is not populated until an asynchronous message is received in response.
   */
  public func isAccessibilityPermissionGranted() -> Bool? {
    return self.inputMethodUtil.accessibilityPermissionGranted
  }

  /**
   * return trues if every installation task has been completed
   */
  public func isInstallationComplete() -> Bool {
    guard let state = self.installationState else { return false }
    
    return state.isComplete
  }
  
  /**
   * Returns the current incompleted installation task, if there is one.
   * Note that this function determines the order in which the tasks are executed as they are stored in an unsorted Set.
   */
  public func currentTask() -> InstallationTask? {
    guard let state = self.installationState else { return nil }
    guard self.installationPhase.hasTasks else {
      Logger.app.error("the installation phase \(self.installationPhase.rawValue, privacy: .public) has no tasks")
      LogUtil.errorBreadcrumb("the installation phase \(self.installationPhase.rawValue) has no tasks", category: .app)
      return nil
    }

    let incompleteTasks = state.tasks.filter { !$0.isComplete }
    
    if let incompleteTask = incompleteTasks.first(where: { $0.taskType == .prepareNewInstall }) {
      return incompleteTask
    } else if let incompleteTask = incompleteTasks.first(where: { $0.taskType == .prepareNewRepair }) {
      return incompleteTask
    } else if let incompleteTask = incompleteTasks.first(where: { $0.taskType == .enableInputMethod }) {
      return incompleteTask
    } else if let incompleteTask = incompleteTasks.first(where: { $0.taskType == .confirmEnabled }) {
      return incompleteTask
    } else if let incompleteTask = incompleteTasks.first(where: { $0.taskType == .requestAccess }) {
      return incompleteTask
    } else if let incompleteTask = incompleteTasks.first(where: { $0.taskType == .confirmAccess }) {
      return incompleteTask
    } else if let incompleteTask = incompleteTasks.first(where: { $0.taskType == .requestRestart }) {
      return incompleteTask
    } else if let incompleteTask = incompleteTasks.first(where: { $0.taskType == .confirmRestart }) {
      return incompleteTask
    }
    
    return nil
  }
 
  /**
   * Executes the specified installation task.
   */
  func executeTask(_ task: InstallationTask) {
    guard self.installationState != nil else { return }
    guard self.installationPhase.hasTasks else {
      Logger.app.error("executeTask: the installation phase \(self.installationPhase.rawValue) has no tasks")
      LogUtil.errorBreadcrumb("executeTask: the installation phase \(self.installationPhase.rawValue) has no tasks", category: .app)
      return
    }

    var completedTask = false
    
    switch task.taskType {
    case .prepareNewInstall:
      completedTask = true
    case .prepareNewRepair:
      completedTask = true
    case .enableInputMethod:
      if self.registerAndEnableKeymanInputMethod() {
        completedTask = true
        self.awaitingInputMethodEnabledConfirmation = true
      }
    case .confirmEnabled:
      completedTask = self.isKeymanInputMethodEnabled()
      if !completedTask {
        self.relaunchConfigurationApp()
      }
    case .requestAccess:
      completedTask = self.requestAccessibility()
    case .confirmAccess:
      self.checkAccessibilityPermissionGranted()
      // this task is completed asynchronously when the response is returned from the input method
      completedTask = false
    case .requestRestart:
      completedTask = self.notifyUserPromptedToRestart()
    case .confirmRestart:
      completedTask = self.checkUserHasRestarted()
    }
    
    if completedTask {
      self.updateTaskAsCompleted(taskType: task.taskType)
    }
  }

  /**
   * Marks the specified task as completed and saves it to the UserDefaults.
   * Note that this actually creates a copy of the InstallationState object and updates
   * the property in InstallationCheck with the new reference.
   */
  public func updateTaskAsCompleted(taskType: InstallationTaskType) {
    Logger.app.debug("executeTask: \(taskType.rawValue, privacy: .public) completed")
    if let existingState = self.installationState {
      let updatedState = InstallationState.createCopyWithCompletedTask(from: existingState, with: taskType)
      self.installationCheck.installationState = updatedState
      self.writeInstallationState()
    }
    
    // whenever a task is completed, update the installInProgress flag
    self.installInProgress = self.installationCheck.installationPhase.isActiveInstallation
  }

  /**
   * Executes the current incomplete installation task, if one remains.
   */
  public func executeCurrentInstallationTask() {
    if let installTask = self.currentTask() {
      self.executeTask(installTask)
    }
  }
  
  /**
   * Run the Keyman input method as a subprocess to migrate data to the shared space and immediately exit
   */
  public func migrateData() -> Bool {
    let success = self.installationCheck.migrateData()
    Logger.app.debug("migration suceeded: \(success)")
    return success
  }
  
  /**
   * Save the installation state
   */
  func writeInstallationState() {
    guard let state = self.installationState else { return }

    self.defaultsRepository.writeInstallationState(state.toUserDefaultsDictionary())
  }

  /**
   * Record that the installation complete view has been shown to the user
   */
  public func setHasDisplayedInstallationComplete() {
    if let existingState = self.installationState {
      let updatedState = InstallationState.createCopy(from: existingState)
      updatedState.hasDisplayedInstallComplete = true
      self.installationCheck.installationState = updatedState
      self.writeInstallationState()
    }
  }
  
  /**
   * Return whether the installation complete view has been shown to the user
   */
  func getHasDisplayedInstallationComplete() -> Bool {
    guard let state = self.installationState else { return false }
    
    return state.hasDisplayedInstallComplete
  }
  
  /**
   * Write the time that the user was requested to restart their machine
   */
  func writeRestartRequestTime() {
    if let existingState = self.installationState {
      let updatedState = InstallationState.createCopy(from: existingState)
      updatedState.dateRestartRequested = Date()
      self.installationCheck.installationState = updatedState
      self.writeInstallationState()
    }
  }

  /**
   * Read the time that the user was requested to restart their machine
   */
  func readRestartRequestTime() -> Date? {
    guard let state = self.installationState else { return nil }
    
    return state.dateRestartRequested
  }
  
  /**
   * Notify that the user has been prompted to restart the machine.
   */
  public func notifyUserPromptedToRestart() -> Bool {
    self.writeRestartRequestTime()
    return true
  }
  
  /**
   * Check whether the user has restarted by comparing the latest startup time to the time we requested the user to restart
   */
  public func checkUserHasRestarted() -> Bool {
    var hasRestarted = false
    
    guard let state = self.installationState else { return false }

    if let timeRestartRequested = state.dateRestartRequested {
      if let mostRecentStartupTime = self.getMostRecentRestartTime() {
        hasRestarted = mostRecentStartupTime > timeRestartRequested
        Logger.app.debug("mostRecentStartupTime: \(mostRecentStartupTime), timeRestartRequested: \(timeRestartRequested)")
      }
    }
    Logger.app.debug("validateRestarted: \(hasRestarted)")
    return hasRestarted
  }
  
  /**
   * return the last time the system was booted
   */
  func getMostRecentRestartTime() -> Date? {
    var timeSince1970 = timeval()
    var size = MemoryLayout<timeval>.size
    
    // Query the kernel for the boot time
    let result = sysctlbyname("kern.boottime", &timeSince1970, &size, nil, 0)
    
    if result == 0 {
      // Convert the timeval (seconds since 1970) into a Swift Date
      return Date(timeIntervalSince1970: Double(timeSince1970.tv_sec) + Double(timeSince1970.tv_usec) / 1_000_000.0)
    } else {
      return nil
    }
  }
  
  /**
   * Open System Settings to Keyboard > Input Sources
   *
   * This is 'reliable' because it kills System Settings first if it is open, and reopens it
   */
  public func openSystemSettingsInputSourcesReliably() {
    self.inputMethodUtil.openSystemSettingsPaneReliably(urlString: "x-apple.systempreferences:com.apple.Keyboard-Settings.extension?InputSources")
  }

  /**
   * Open System Settings to the Privacy & Security > Accessibility
   * In macOS 27 Golden Gate, this pane is renamed from Accessibility to 'Device Control and Data Access'
   *
   * This is 'reliable' because it kills System Settings first if it is open, and reopens it
   */
  public func openSystemSettingsAccessibilityReliably() {
    self.inputMethodUtil.openSystemSettingsPaneReliably(urlString: "x-apple.systempreferences:com.apple.settings.PrivacySecurity.extension?Privacy_Accessibility")
  }

  /**
   * used to report on some current state
   */
  public func debug() {
    var permissionString = "unknown"
    if let permissionGranted = self.isAccessibilityPermissionGranted() {
      permissionString = permissionGranted ? "granted" : "denied"
    }

    let version = (try? inputMethodUtil.getKeymanInputMethodVersion()) ?? "unknown"
    let enabled = inputMethodUtil.isKeymanInputMethodEnabled()
    let running = inputMethodUtil.isKeymanInputMethodRunning()

    Logger.app.debug("Keyman status, version: \(version, privacy: .private), enabled: \(enabled), running: \(running), permissionGranted: \(permissionString)")
  }

  /**
   * register may need to happen before enabling
   */
  public func registerKeymanInputMethod() -> Bool {
    let success = self.inputMethodUtil.registerKeymanInputMethod()
    Logger.app.debug("registerKeymanInputMethod suceeded: \(success)")
    
    return success
  }
  
  /**
   * set Keyman as the current input method (same effect as choosing Keyman in the input source menu)
   */
  public func selectKeymanInputMethod() -> Bool {
    let success = self.inputMethodUtil.selectKeymanInputMethod()
    Logger.app.debug("selectKeymanInputMethod suceeded: \(success)")

    return success
  }
  
  /**
   * true if the system recognizes Keyman as an enabled input method
   */
  public func isKeymanInputMethodEnabled() -> Bool {
    return inputMethodUtil.isKeymanInputMethodEnabled()
  }
  
  /**
   * ask the system to enable the Keyman input method
   * register it first, just to be safe
   */
  public func registerAndEnableKeymanInputMethod() -> Bool {
    var success = self.inputMethodUtil.registerKeymanInputMethod()
    if success {
      success = self.inputMethodUtil.enableKeymanInputMethod()
    }
    
    Logger.app.debug("enableKeymanInputMethod suceeded: \(success)")
    return success
  }
  
  /**
   * call Keyman as a separate process with an argument that checks whether accessibility has been granted by the user
   */
  public func checkAccessibilityPermissionGranted() {
    self.installationCheck.doAsyncAccessibilityCheck()
  }
  
  /**
   * Call Keyman as a separate process with an argument that requests the system to prompt the user to grant accessibility.
   * To learn the result, we must poll with `checkAccessibilityPermissionGranted()`
   */
  public func requestAccessibility() -> Bool {
    var requested = false
  
    requested = self.inputMethodUtil.invokeKeymanInputMethodRequestAccess()
    Logger.app.debug("requestAccessibility called, requested: \(requested)")

    return requested
  }

  /**
   * Restart the configuration app so that it will be able to query whether the
   * input method is enabled and receive an accurate response.
   */
  public func relaunchConfigurationApp() {
    Logger.app.debug("relaunchConfigurationApp")
    let url = Bundle.main.bundleURL
    
    let process = Process()
    process.executableURL = URL(fileURLWithPath: "/usr/bin/open")
    process.arguments = ["-n", url.path]
    
    do {
      try process.run()
      NSApp.terminate(nil)
    } catch {
      Logger.app.error("failed to relaunch app: \(error)")
    }
  }

  /**
   * kill the Keyman Input Method process
   */
  public func killKeymanInputMethod() -> Bool {
    return self.inputMethodUtil.killKeymanInputMethod()
  }
  
  /**
   * disable Keyman as an Input Method
   */
  public func disableKeymanInputMethod() -> Bool {
    return self.inputMethodUtil.disableKeymanInputMethod()
  }
  
  /**
   * Completely uninstall Keyman -- as much as possible, anyway.
   * We cannot remove the Keyman permission from Settings > Privacy & Security > Accessibility
   */
  @MainActor
  public func uninstall() {
    Logger.app.debug("uninstall")
    guard !uninstallInProgress else { return }   // blocks double-click
    
    uninstallInProgress = true
    self.moveConfigAppToTrashAndCleanup()
  }

  /**
   * Cancel the uninstall and pause to notify user before dismissing dialog
   * Variable delay amount provided because we don't really need much when the user
   * has directly clicked the cancel button on the Uninstall window, but a longer
   * delay is helpful if the cancel happened in response to a security check.
   */
  func cancelUninstallWithDelay(delayInSeconds: Double) {
    Logger.app.debug("user canceled uninstall")
    self.uninstallState = .canceled
    DispatchQueue.main.asyncAfter(deadline: .now() + delayInSeconds) { [weak self] in
      if self?.uninstallState == .canceled {
        self?.uninstallState = .dismissed
      }
    }
  }
  
  /**
   * Cancel the uninstall and pause to notify user that it was due
   * to permission being denied, then dismiss dialog
   */
  func uninstallPermissionDenied() {
    Logger.app.debug("uninstallPermissionDenied")
    self.uninstallState = .permissionDenied
    DispatchQueue.main.asyncAfter(deadline: .now() + 1.2) { [weak self] in
      if self?.uninstallState == .permissionDenied {
        self?.uninstallState = .dismissed
      }
    }
  }
  
  /**
   * Notify that permission was already denied before this request occurred
   */
  func uninstallPermissionDeniedPreviously() {
    Logger.app.debug("uninstallPermissionDeniedPreviously")
    self.uninstallState = .permissionDeniedPreviously
  }

  /**
   * Reset the state of uninstall to idle after canceled uninstall
   */
  func resetUninstallState(){
    self.uninstallState = .idle
  }
  
  /**
   * Pause to notify the user that the uninstall was a success before terminating the app.
   */
  private func terminateConfigAppAfterDelay() {
    DispatchQueue.main.asyncAfter(deadline: .now() + 2.0) {
      NSApp.terminate(nil)
    }
  }
  
  /**
   * Move the config app to the trash, and if it succeeds, then clean up everything else.
   * In the default case (provided the user has not moved the config app to a user-owned directory),
   * trashing the config app will prompt the user for permission. We must be sure to not
   * uninstall any Keyman elements until that permission is provided.
   */
  @MainActor
  private func moveConfigAppToTrashAndCleanup() {
    let configAppUrl = Bundle.main.bundleURL
    
    Logger.app.debug("moveConfigAppToTrashAndCleanup, configAppUrl: \(configAppUrl)")
    
    Task { @MainActor in
      defer { self.uninstallInProgress = false }

      // Try NSWorkspace first; succeeds silently if the user owns the app bundle.
      if (try? await NSWorkspace.shared.recycle([configAppUrl])) == nil {
        // if the ability to access Finder was denied earlier provide a specific notification
        guard self.checkFinderAutomationPermission() != .denied else {
          Logger.app.error("moveToTrashUsingFinder denied Finder automation permission earlier")
          self.uninstallPermissionDeniedPreviously()
          return
        }
        
        // Fall back to Finder for root-owned .pkg installs, which triggers the macOS password/Touch ID prompt.
        let result: FinderTrashResult = await self.moveToTrashUsingFinder(url: configAppUrl)
        
        switch result {
        case .success:
          // proceed to cleanup below
          break
          
        case .userCanceled:
          Logger.app.debug("moveToTrashUsingFinder canceled by user via Finder")
          self.cancelUninstallWithDelay(delayInSeconds: 1.2)
          return
          
        case .permissionDenied:
          Logger.app.error("moveToTrashUsingFinder denied Finder automation permission")
          self.uninstallPermissionDenied()
          return
          
        case .failed(let message):
          Logger.app.error("moveToTrashUsingFinder failed via Finder: \(message)")
          self.cancelUninstallWithDelay(delayInSeconds: 1.2)
          return
        }
      }
      
      self.performCleanupAndQuit()
    }
  }
  
  /**
   * returned by the function below to indicate the result when attempting to move the config app to the trash
   */
  enum FinderTrashResult {
    case success
    case userCanceled      // User clicked Cancel on Finder's password/confirmation prompt (-128)
    case permissionDenied  // User denied "Control Finder" TCC prompt (-1743)
    case failed(String)    // Any other error
  }
  
  /**
   * Execute AppleScript that instructs Finder to trash the app and determine
   * whether it was trashed successfully, canceled or denied permissions to talk to Finder.
   */
  func moveToTrashUsingFinder(url: URL) async -> FinderTrashResult {
    let escapedPath = url.path
      .replacingOccurrences(of: "\\", with: "\\\\")
      .replacingOccurrences(of: "\"", with: "\\\"")
    
    let source = """
      tell application "Finder"
          delete POSIX file "\(escapedPath)"
      end tell
      """
    
    // run AppleScript off the main actor so it doesn't block UI updates while waiting for the prompt
    return await Task.detached(priority: .userInitiated) {
      var errorDict: NSDictionary?
      guard let script = NSAppleScript(source: source) else {
        return .failed("Could not initialize AppleScript.")
      }
      
      script.executeAndReturnError(&errorDict)
      
      if let error = errorDict,
         let errorNumber = error[NSAppleScript.errorNumber] as? Int {
        switch errorNumber {
        case -128:
          // User clicked Cancel on the Finder authentication/trash dialog
          return .userCanceled
        case -1743:
          // User clicked "Don't Allow" on the Automation TCC prompt
          return .permissionDenied
        default:
          let message = error[NSAppleScript.errorMessage] as? String ?? "Unknown error (\(errorNumber))"
          return .failed(message)
        }
      }
      
      // In some cases, the Finder operation may be canceled by the user without returning an error.
      // If the app still exists, then assume that the user canceled even though errorDict was nil.
      if FileManager.default.fileExists(atPath: url.path) {
        return .userCanceled
      }
      
      return .success
    }.value
  }
  
  /**
   * Now that it is confirmed that the config app can be trashed, remove all the other
   * Keyman components and settings.
   */
  @MainActor
  private func performCleanupAndQuit() {
    
    Logger.app.debug("performCleanupAndQuit")
    
    // disable and unregister the input method
    _ = self.disableKeymanInputMethod()
    
    // remove the Input Method bundle first so launchd does not find respawn it
    self.inputMethodUtil.deleteKeymanInputMethod()
    
    // terminate the input method
    _ = self.inputMethodUtil.killKeymanInputMethod()
    
    // remove all UserDefaults for group and app
    self.defaultsRepository.clearDefaults()
    
    // remove all Keyman data from disk
    self.packageRepository.deleteGroupContainer()
    
    // update published state to show checkmark, then quit
    self.uninstallState = .complete
    self.terminateConfigAppAfterDelay()
  }
  
  /**
   * returned by the function below to indicate whether the config app
   * has access to control the Finder via AppleEvents
   */
  enum FinderAutomationStatus {
      case authorized
      case denied
      case notDetermined
  }

  /**
   * Before attempting to send an AppleScript, check and see if the user denied access for
   * the config app to control the Finder.
   * The is important to check beforehand so we can tell the user to add the access
   * instead of silently failing to trash the config app.
   */
  func checkFinderAutomationPermission() -> FinderAutomationStatus {
    let finderBundleID = "com.apple.finder"
    var targetDesc = AEAddressDesc()
    
    // Create an Apple Event target descriptor for Finder
    let createStatus = finderBundleID.withCString { cString in
      AECreateDesc(
        DescType(typeApplicationBundleID),
        cString,
        strlen(cString),
        &targetDesc
      )
    }
    
    guard createStatus == noErr else {
      return .notDetermined
    }
    defer { AEDisposeDesc(&targetDesc) }
    
    // askUserIfNeeded = false ensures no prompt is triggered during the check
    let status = AEDeterminePermissionToAutomateTarget(
      &targetDesc,
      typeWildCard,
      typeWildCard,
      false
    )
    
    switch status {
    case noErr:
      return .authorized
    case OSStatus(errAEEventNotPermitted): // -1743
      return .denied
    case -1744: // errAEEventWouldRequireUserPrompt
      return .notDetermined
    default:
      return .notDetermined
    }
  }
}
