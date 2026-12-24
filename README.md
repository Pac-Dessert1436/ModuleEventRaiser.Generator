# ModuleEventRaiser.Generator
A lightweight VB.NET source generator that automatically creates **RaiseEvent** helper methods for events declared in `Module`s. It has a small footprint, no runtime dependencies, and generates code only at compile time.

The source generator is **enterprise-ready and fully compatible with `Option Infer Off`**, making it suitable for healthcare, financial, and other regulated industries with strict coding standards. Memory management for strong event references is explained in [Important Notes on This Package](#important-notes-on-this-package) in this documentation.

> **v1.2.7 Update**: Added `<EnableWeakMulticast>` support, fixed module and namespace collisions, and aligned weak event helper names with their generated `*Weak` companion events. The `WeakMulticastEvent` class _now enforces explicit strong typing_, achieving true `Option Infer Off` compatibility.
>
> **v1.2.0**: ⚠️ **BREAKING CHANGE** - Unified event scheduler architecture. Each module now has an `EventScheduler` property instead of a separate scheduler module. Cleaner design, better encapsulation, same powerful functionality. See [Breaking Change in v1.2.0](#breaking-change-in-v120).

## 📦 Version Notes

### v1.2.7: Namespace and Weak-Event Improvements

- **Fixed module accessibility per module** - Each generated partial module now preserves its own `Public` or `Friend` accessibility instead of relying on shared transform state.
- **Fixed namespace collisions** - Modules with the same name in different namespaces now generate separate source files.
- **Added `<EnableWeakMulticast>` source generation** - Marking an event with the attribute generates a weak companion custom event and weak raise, async, and scheduling helpers.
- **Legacy compatibility hardening** - Generated scheduler and weak-event helpers no longer depend on modern `ArgumentNullException.ThrowIfNull` APIs or implicit type inference.

Example:
```vb
<EnableWeakMulticast>
Public Event ActorUpdate(dt As Single)
```

This generates:
- `ActorUpdateWeak`, backed by `WeakMulticastEvent(Of Action(Of Single))`
- `RaiseEvent_ActorUpdateWeak(dt As Single)`
- `RaiseEventAsync_ActorUpdateWeak(dt As Single, Optional withDelaySec As Double = 0)`
- `ScheduleEvent_ActorUpdateWeak(dt As Single, Optional withPriority As Integer = 0)`

### v1.2.5.1: Reliable Builds, Efficient Scheduler

- **Added missing namespace imports** - Ensures generated code compiles even when `System.Threading.Tasks` is not explicitly imported. _If you are targeting a legacy framework or have removed `System.Linq` and `System.Threading.Tasks` from your project-level imports, upgrade to 1.2.5 and reload your project to regenerate the source._
> **Note**: If you cannot upgrade to 1.2.5.1, configure your project-level imports on your legacy VB.NET projects:
> ```xml
> <ItemGroup>
>   <Import Include="System.Threading.Tasks" />
>   <Import Include="System.Linq" />
> </ItemGroup>
> ```
- **Removed the `_nextOrder` field from `ModuleEventScheduler`** - This field was unnecessary and could increase memory usage. The scheduler now preserves ordering using the current `_pendingEvents.Count`, reducing allocations while keeping stable priority-based execution.
- **More robust error handling in `ModuleEventScheduler`** - Improved exception logging and tracing in the `RaiseScheduledEvents` method to help diagnose and resolve issues more effectively. _The previous version (1.2.5) has been deprecated, because `loggerAction?.Invoke(ex)` can swallow exceptions silently when `loggerAction` is not provided._

### v1.2.4: `Friend Event` Accessibility Fix

This update fixes a hidden bug in the source generator's `Friend Event` handling path. Generated event trigger methods for `Friend Event` declarations were incorrectly emitted as `Internal Sub` or `Internal Async Function` instead of preserving their intended `Friend` accessibility.

The fix restores correct access-level behavior for `Friend Event` trigger methods, and ensures the generator supports **Public**, **Friend**, and **Private** events consistently in VB.NET modules. _If your project uses `Friend Event` declarations, upgrade to v1.2.4 to avoid compilation and visibility issues._

### v1.2.3: Quality and Correctness Improvements

**Major improvements** to `ModuleEventScheduler` and `WeakMulticastEvent` focusing on correctness, thread safety, and API ergonomics.

#### `ModuleEventScheduler` Improvements:
- **Stable FIFO ordering within same priority** - Events scheduled with equal priority values now reliably execute in the order they were added (previously relied on LINQ's unstable sort)
- **Internal data structure refinement** - Switched from `Queue(Of EventItem)` to `List(Of EventItem)` with a monotonic `Order` field for semantically correct priority-plus-order sorting
- **Explicit `System.Linq` import** - The generated `ModuleEventScheduler` now explicitly imports the `System.Linq` namespace. Starting with .NET SDK 7, VB.NET projects implicitly import common namespaces at the project level, so modern projects always have `System.Linq` available. _However, some older VB.NET projects (or those with custom project-level imports) may not. Adding the `System.Linq` import to generated source ensures consistent compilation across all project types._

#### `WeakMulticastEvent` Improvements:
- **Race-condition-safe weak references** - Replaced the old non-generic `WeakReference` with `WeakReference(Of TDelegate)`, using `TryGetTarget()` instead of the broken `IsAlive` → `Target` pattern (which had a time-of-check/time-of-use race condition with the GC)
- **NullReferenceException fix in `RemoveHandler`** - Previously, accessing `wr.Target.Equals(handler)` after `wr.IsAlive` returned `True` could still fail if GC collected the target in between. Now uses the `HandlerEntry` struct with `MethodInfo` + target tracking for reliable matching
- **`ActiveHandlerCount` no longer mutates state** - Property getter previously called `RemoveAll()` inside the lock, modifying the collection from a read-only property. Now purely counts live handlers without side effects
- **`RemoveDeadHandlers()` public method** - Explicit API for scavenging handlers whose targets have been garbage collected
- **Null guard on `RemoveHandler(Nothing)`** - No longer throws unexpectedly when called with a null handler
- **Better delegate matching** - The new `HandlerEntry` struct compares both `MethodInfo` and target object for accurate handler removal

## Breaking Change in v1.2.0

**Major Improvement**: Replaced per-module scheduler modules with a unified architecture

#### What Changed?
- **Before**: Separate scheduler modules like `MyEventsEventScheduler` for each event module
- **After**: Single `ModuleEventScheduler` class + `EventScheduler` property on each module
- **Access Pattern**: `MyEvents.EventScheduler.RaiseScheduledEvents()` instead of `MyEventsEventScheduler.RaiseScheduledEvents()`

#### Migration Guide:
1. Replace all `{ModuleName}EventScheduler.Method()` calls with `{ModuleName}.EventScheduler.Method()`
2. No changes needed for `ScheduleEvent_xxx` methods - they work exactly the same
3. Example: `MyEventsEventScheduler.RaiseScheduledEvents()` → `MyEvents.EventScheduler.RaiseScheduledEvents()`

#### Benefits:
- Better encapsulation with module-owned scheduler instances
- Cleaner code generation (single scheduler class instead of multiple modules)
- Improved IntelliSense through property-based access
- Same powerful functionality (priority scheduling, thread safety, etc.)

## Important Notes on This Package
### ⚠️ Critical: Memory Management with Events
Events declared in VB.NET modules and raised via this package involve **standard .NET strong references**. When your event handlers subscribed in module events are linked to short-lived objects, keep in mind that **the event handlers MUST be always removed** the moment the short-lived objects are disposed:

```vb
Public NotInheritable Class MyApp
    Implements IDisposable

    Private _state As AppState
    Private _isDisposed As Boolean
    ' ... more fields & properties ...

    Public Sub New()
        AddHandler MyEvents.StateChanged, AddressOf OnStateChanged
    End Sub

    ' ... more instance/static methods ...

    Public Sub Dispose() Implements IDisposable.Dispose
        Dispose(disposing:=True)
        GC.SuppressFinalize(Me)
    End Sub

    Protected Overridable Sub Dispose(disposing As Boolean)
        If Not _isDisposed Then
            If disposing Then
                ' CRITICAL: Remove event handlers right here!
                RemoveHandler MyEvents.StateChanged, AddressOf OnStateChanged

                ' ... more managed resources disposed here ...
            End If
            ' Optional: Dispose unmanaged resources
            _isDisposed = True
        End If
    End Sub
End Class
```
**Why this matters**: The package does NOT contain methods that automatically remove event handlers. NEITHER would the native `Handles` keyword in VB.NET automatically do so. *__Without proper cleanup, especially when the event publishers are long-lived in your VB.NET app, the memory leak will definitely take place.__*

### Exception Handling in `RaiseScheduledEvents` Method (Available in v1.2.5.1)

The `RaiseScheduledEvents` method supports two optional exception-handling overloads:

- `Action(Of Exception)` logs or records each exception and continues raising the remaining scheduled events.
- `Func(Of Exception, Boolean)` lets the callback decide whether to rethrow: return `True` to rethrow, or `False` to continue.

**Action callback example:**
``` vb
EventScheduler.RaiseScheduledEvents(
    loggerAction:=Sub(ex As Exception) Debug.WriteLine($"Error raising event: {ex.Message}")
)
```

**Function callback example:**
```vb
EventScheduler.RaiseScheduledEvents(
    loggerAction:=Function(ex As Exception)
                      Debug.WriteLine($"Error raising event: {ex.Message}")
                      Return False
                  End Function)
```

> **Note**: If no callback is provided, the scheduler traces the exception and breaks only when a debugger is attached. Pending events are cleared before execution; use callbacks to decide whether an exception should stop the remaining actions.

## Key Features
- **Automatic Event Raiser Generation**: Creates `RaiseEvent_xxx` methods for all events in your modules
- **Universal Parameter Support**: Works with any event parameter types (primitives, strings, custom classes, etc.)
- **Zero Runtime Overhead**: Compile-time only code generation with no runtime dependencies
- **Asynchronous Event Support**: `RaiseEventAsync_xxx` methods for non-blocking event raising (v1.0.9+)
- **Smart Import Management**: Automatically adds required `Imports` statements for recognized types
- **Clean, Intuitive API**: Easy-to-use methods that follow VB.NET best practices

### Advanced Features
- **Priority-Based Event Scheduling**: Control event execution order with priority values (v1.1.7+)
- **Stable FIFO Ordering**: Events with the same priority are raised in insertion order (v1.2.3+)
- **Enhanced Asynchronous Methods**: Optional delay support with validation for precise timing control (v1.1.7+)
- **Unified Scheduler Architecture**: Each module gets an `EventScheduler` property for clean encapsulation (v1.2.0+)
- **Weak Event Support**: `<EnableWeakMulticast>` generates an `EventNameWeak` companion event plus matching raise, async, and scheduling helpers (v1.2.7+)
- **Race-Condition-Safe Weak References**: Uses `WeakReference(Of T).TryGetTarget()` for reliable handler tracking (v1.2.3+)
- **Delegate Pattern Detection**: Supports both traditional parameter lists and delegate-based events like `As EventHandler` (v1.1.3+)
- **Multi-Module Support**: Resolves ambiguity in method calls across multiple event modules (v1.1.6+)
- **Enterprise-Grade Namespace Handling**: Perfectly supports multi-namespace projects for large-scale applications (v1.1.7.9+)
- **Strict Coding Standards**: Fully compatible with `Option Infer Off` for regulated industries (v1.1.7.9+)
- **Legacy .NET Compatibility**: Works seamlessly with .NET 6.0, .NET 7.0, and newer versions (v1.1.7.10+)
- **Accessibility Awareness**: Properly handles Public/Friend module access levels (v1.1.8+)
- **Polished Generated Code**: Clean, well-documented output with explicit `Imports` and immutable structure fields

## Usage Example

### Basic Single Namespace Usage
Define your events in a partial module (like `MyEvents.vb`), which will be located in your project's root namespace:
```vb
Partial Public Module MyEvents
    Public Event TemperatureChanged(temperature As Double)
    Public Event HumidityChanged(humidity As Double)
    Public Event LightLevelChanged(lightLevel As Integer)
End Module
```

### Multi-Namespace Support

Define event modules in different namespaces for better organization. Note that these namespace declarations are nested under the project's root namespace:

**GameEvents.vb** (in `{RootNamespace}.Events` namespace):
```vb
Namespace Events
    Partial Public Module GameEvents
        Public Event PlayerDied(playerId As Integer)
        Public Event ScoreUpdated(newScore As Integer)
        Public Event LevelCompleted(levelId As Integer)
    End Module
End Namespace
```

**UIEvents.vb** (in `{RootNamespace}.UI.Events` namespace):
```vb
Namespace UI.Events
    Partial Public Module UIEvents
        Public Event ButtonClicked(buttonName As String)
        Public Event MenuOpened(menuId As Integer)
        Public Event DialogClosed(dialogId As Integer)
    End Module
End Namespace
```

**AudioEvents.vb** (in `{RootNamespace}.Audio.Events` namespace):
```vb
Namespace Audio.Events
    Partial Public Module AudioEvents
        Public Event SoundPlayed(soundId As Integer)
        Public Event MusicChanged(trackId As Integer)
        Public Event VolumeChanged(newVolume As Double)
    End Module
End Namespace
```

Each namespace is handled independently so the generated code remains correct.

### Output: Generated Event Raiser Methods
```vb
Option Explicit On
Option Strict On
Option Infer Off

Imports System
' Necessary imports (and namespace declaration) are automatically added here.

Partial Public Module MyEvents
    Public Sub RaiseEvent_TemperatureChanged(temperature As Double)
        RaiseEvent TemperatureChanged(temperature)
    End Sub

    Public Sub RaiseEvent_HumidityChanged(humidity As Double)
        RaiseEvent HumidityChanged(humidity)
    End Sub

    Public Sub RaiseEvent_LightLevelChanged(lightLevel As Integer)
        RaiseEvent LightLevelChanged(lightLevel)
    End Sub

    ' --- Asynchronous event raising methods (available in version 1.0.9+) ---
    Public Async Function RaiseEventAsync_TemperatureChanged(temperature As Double, Optional withDelaySec As Double = 0) As Task
        If withDelaySec < 0 Then Throw New ArgumentOutOfRangeException(NameOf(withDelaySec), "Delay seconds must be non-negative.")
        If withDelaySec > 0 Then Await Task.Delay(TimeSpan.FromSeconds(withDelaySec))
        Await Task.Run(Sub() RaiseEvent TemperatureChanged(temperature))
    End Function

    Public Async Function RaiseEventAsync_HumidityChanged(humidity As Double, Optional withDelaySec As Double = 0) As Task
        If withDelaySec < 0 Then Throw New ArgumentOutOfRangeException(NameOf(withDelaySec), "Delay seconds must be non-negative.")
        If withDelaySec > 0 Then Await Task.Delay(TimeSpan.FromSeconds(withDelaySec))
        Await Task.Run(Sub() RaiseEvent HumidityChanged(humidity))
    End Function

    Public Async Function RaiseEventAsync_LightLevelChanged(lightLevel As Integer, Optional withDelaySec As Double = 0) As Task
        If withDelaySec < 0 Then Throw New ArgumentOutOfRangeException(NameOf(withDelaySec), "Delay seconds must be non-negative.")
        If withDelaySec > 0 Then Await Task.Delay(TimeSpan.FromSeconds(withDelaySec))
        Await Task.Run(Sub() RaiseEvent LightLevelChanged(lightLevel))
    End Function

    ' --- Event scheduling methods (available in version 1.1.2+) ---
    Public Sub ScheduleEvent_TemperatureChanged(temperature As Double, Optional withPriority As Integer = 0)
        MyEvents.EventScheduler.ScheduleEventAction(Sub() RaiseEvent TemperatureChanged(temperature), withPriority)
    End Sub

    Public Sub ScheduleEvent_HumidityChanged(humidity As Double, Optional withPriority As Integer = 0)
        MyEvents.EventScheduler.ScheduleEventAction(Sub() RaiseEvent HumidityChanged(humidity), withPriority)
    End Sub

    Public Sub ScheduleEvent_LightLevelChanged(lightLevel As Integer, Optional withPriority As Integer = 0)
        MyEvents.EventScheduler.ScheduleEventAction(Sub() RaiseEvent LightLevelChanged(lightLevel), withPriority)
    End Sub
End Module

' --- Event scheduler property (NEW in version 1.2.0) ---
' Each module now has an EventScheduler property that provides access to the unified ModuleEventScheduler
' The ModuleEventScheduler class is generated once globally and shared across all modules
Partial Public Module MyEvents
    ''' <summary>
    ''' Provides access to the unified event scheduler for this module.
    ''' </summary>
    ''' <value>A shared instance of <see cref="ModuleEventScheduler"/> for scheduling and raising events.</value>
    ''' <remarks>
    ''' This property provides a thread-safe mechanism to schedule events to be raised later,
    ''' which is particularly useful in game development frameworks (MonoGame, FNA, Unity, etc.)
    ''' where raising events during the update phase can cause performance issues.
    ''' </remarks>
    Public ReadOnly Property EventScheduler As New ModuleEventScheduler
End Module
```

### Unified Event Scheduler Class
```vb
Option Explicit On
Option Strict On
Option Infer Off
Imports System
Imports System.Collections.Generic
Imports System.Linq
Imports System.Diagnostics

''' <summary>
''' Provides a unified event scheduling mechanism for modules, allowing events to be deferred until a later time.
''' </summary>
''' <remarks>
''' <para>
''' This class is especially useful in game development frameworks such as MonoGame, FNA, and Unity,
''' where raising events during the update phase can lead to performance issues or race conditions.
''' By scheduling events for later execution, typically during the draw phase, you can keep frame rates
''' stable and make event handling more predictable.
''' </para>
''' <para>
''' <b>Priority System:</b> Events can be scheduled with different priority values. Higher-priority
''' events are raised first. When multiple events share the same priority, they are raised in
''' first-in, first-out (FIFO) order.
''' </para>
''' <para>
''' <b>Thread Safety:</b> All methods in this class are thread-safe and may be called from any thread.
''' </para>
''' <para>
''' <b>Usage Example:</b>
''' <code lang="vb">
''' ' Schedule an event with the default priority by wrapping a RaiseEvent call
''' EventScheduler.ScheduleEventAction(
'''     Sub()
'''         Debug.WriteLine($"[ModuleEventScheduler] MyEvent raised with args: {{arg1}}, {{arg2}}")
'''         RaiseEvent_MyEvent(arg1, arg2)
'''     End Sub)
'''
''' ' Schedule a high-priority event in the same way
''' EventScheduler.ScheduleEventAction(
'''     Sub()
'''         Debug.WriteLine($"[ModuleEventScheduler] CriticalEvent raised with data: {{data}}")
'''         RaiseEvent_CriticalEvent(data)
'''     End Sub, priorityValue:=10)
'''
''' ' Later, typically during the Draw phase in the game framework:
''' EventScheduler.RaiseScheduledEvents()
''' </code>
''' </para>
''' </remarks>
Public NotInheritable Class ModuleEventScheduler
    Private Structure EventItem
        Public ReadOnly [Event] As Action
        Public ReadOnly Priority As Integer
        Public ReadOnly Order As Integer

        Public Sub New([event] As Action, priority As Integer, order As Integer)
            Me.Event = [event]
            Me.Priority = priority
            Me.Order = order
        End Sub
    End Structure

    Private ReadOnly _pendingEvents As New List(Of EventItem)
    Private ReadOnly _lock As New Object

    ''' <summary>
    ''' Schedules an event action for later execution with an optional priority value.
    ''' </summary>
    ''' <param name="eventAction">The event action to schedule. This is typically a lambda that raises an event.</param>
    ''' <param name="priorityValue">The priority value for the event (default value: 0).
    ''' Higher-priority events are raised first. When multiple events share the same priority,
    ''' they are raised in FIFO order.</param>
    ''' <exception cref="ArgumentNullException">Thrown when <paramref name="eventAction"/> is null.</exception>
    ''' <remarks>
    ''' This method is thread-safe and may be called from any thread. The scheduled event will be
    ''' raised when <see cref="RaiseScheduledEvents"/> is invoked.
    ''' </remarks>
    Public Sub ScheduleEventAction(eventAction As Action, Optional priorityValue As Integer = 0)
        If eventAction Is Nothing Then Throw New ArgumentNullException(NameOf(eventAction))
        SyncLock _lock
            _pendingEvents.Add(New EventItem(eventAction, priorityValue, _pendingEvents.Count))
        End SyncLock
    End Sub

    ''' <summary>
    ''' Raises all scheduled event actions and invokes an optional callback for each exception.
    ''' </summary>
    ''' <param name="loggerAction">A callback that logs exceptions. Remaining events continue after the callback returns.</param>
    Public Sub RaiseScheduledEvents(Optional loggerAction As Action(Of Exception) = Nothing)
        If loggerAction Is Nothing Then
            RaiseScheduledEvents(CType(Nothing, Func(Of Exception, Boolean)))
        Else
            RaiseScheduledEvents(Function(ex As Exception)
                                    loggerAction.Invoke(ex)
                                    Return False
                                End Function)
        End If
    End Sub

    ''' <summary>
    ''' Raises all scheduled event actions in priority order and handles exceptions with an optional callback.
    ''' </summary>
    ''' <param name="loggerAction">A function that handles exceptions. Return True to rethrow; return False to continue.</param>
    ''' <remarks>
    ''' <para>
    ''' This method is thread-safe and should be called during a phase where event handling is safe,
    ''' such as during the 'Draw' phase in game frameworks.
    ''' </para>
    ''' <para>
    ''' Events are raised in the following order:
    ''' <list type="number">
    ''' <item><description>Events with higher priority values are raised first</description></item>
    ''' <item><description>Events within the same priority level are raised in FIFO order</description></item>
    ''' </list>
    ''' </para>
    ''' <para>
    ''' After raising all events, the pending events queue is cleared. This method can be called
    ''' multiple times; each call will raise all events that were scheduled since the last call.
    ''' </para>
    ''' </remarks>
    Public Sub RaiseScheduledEvents(loggerAction As Func(Of Exception, Boolean))
        Dim actionsToRaise As Action() = Array.Empty(Of Action)()
        SyncLock _lock
            If _pendingEvents.Count = 0 Then Exit Sub
            actionsToRaise = Aggregate evt As EventItem In _pendingEvents
                             Order By evt.Priority Descending, evt.Order Ascending
                             Select evt.Event Into ToArray()
            _pendingEvents.Clear()
        End SyncLock

        ' Raise all events outside the lock with exception handling/logging.
        ' If `loggerAction` is provided, use it to log exceptions.
        ' Otherwise, trace the error and stop the process if attached.
        For Each atn As Action In actionsToRaise
            Try
                atn.Invoke()
            Catch ex As Exception
                If loggerAction IsNot Nothing Then
                    If loggerAction.Invoke(ex) Then Throw
                Else
                    Trace.TraceError(ex.ToString())
                    If Debugger.IsAttached Then Stop
                End If
            End Try
        Next atn
    End Sub

    ''' <summary>
    ''' Gets the number of events that are currently pending execution.
    ''' </summary>
    ''' <value>The number of pending events.</value>
    ''' <remarks>
    ''' This property is thread-safe and may be called from any thread. It can be useful for debugging
    ''' or for implementing logic that depends on the current number of pending events.
    ''' </remarks>
    Public ReadOnly Property PendingEventCount As Integer
        Get
            SyncLock _lock
                Return _pendingEvents.Count
            End SyncLock
        End Get
    End Property

    ''' <summary>
    ''' Clears all scheduled events without raising them.
    ''' </summary>
    ''' <remarks>
    ''' This method is thread-safe and may be called from any thread. Use it when you need to cancel
    ''' all pending events, such as during scene transitions or when resetting game state. After calling
    ''' this method, <see cref="PendingEventCount"/> will be zero.
    ''' </remarks>
    Public Sub ClearScheduledEvents()
        SyncLock _lock
            _pendingEvents.Clear()
        End SyncLock
    End Sub
End Class
```

## Event Scheduling Usage (Updated in 1.2.3)

The event scheduling system is priority-and-order-based, particularly useful for game frameworks where you need to avoid raising events during critical phases like the update loop. Version 1.2.0 introduces a unified scheduler architecture, and 1.2.3 adds stable FIFO ordering within the same priority.

### Basic Scheduling Usage
```vb
' Schedule an event to be raised later (default priority = 0)
MyEvents.ScheduleEvent_TemperatureChanged(25.5)

' Or schedule the event action directly via the scheduler
MyEvents.EventScheduler.ScheduleEventAction(Sub() Console.WriteLine("Something happened"))

' Raise all scheduled events at an appropriate time (e.g., during Draw phase)
MyEvents.EventScheduler.RaiseScheduledEvents()
```

### Priority-Based Scheduling
```vb
' Schedule events with different priorities
MyEvents.ScheduleEvent_PlayerDied(playerId, withPriority:=10) ' High priority
MyEvents.ScheduleEvent_ScoreUpdated(newScore, withPriority:=5)   ' Medium priority
MyEvents.ScheduleEvent_ParticleEffect(x, y, withPriority:=1)     ' Low priority

' Events with the SAME priority are raised in the ORDER they were scheduled (stable FIFO, v1.2.3+)
MyEvents.ScheduleEvent_UIParticle(p1, withPriority:=1) ' Scheduled first at priority 1
MyEvents.ScheduleEvent_UIParticle(p2, withPriority:=1) ' Scheduled second at priority 1
' → p1 will always be raised before p2

' Raising events will process them in priority order, then insertion order:
' 1. PlayerDied (priority 10)
' 2. ScoreUpdated (priority 5)
' 3. ParticleEffect (priority 1)
' 4. UIParticle p1 (priority 1, scheduled earlier)
' 5. UIParticle p2 (priority 1, scheduled later)
MyEvents.EventScheduler.RaiseScheduledEvents()
```

### Game Framework Example (MonoGame/FNA)
```vb
Public Class Game1
    Inherits Game
    
    Protected Overrides Sub Update(gameTime As GameTime)
        ' During update phase, schedule events instead of raising them immediately
        If playerHealth <= 0 Then
            ' Critical event - high priority
            MyEvents.ScheduleEvent_PlayerDied(playerId, withPriority:=100)
        ElseIf scoreChanged Then
            ' Important but not critical
            MyEvents.ScheduleEvent_ScoreUpdated(newScore, withPriority:=50)
        ElseIf enemyKilled Then
            ' Regular gameplay event
            MyEvents.ScheduleEvent_EnemyKilled(enemyId, withPriority:=10)
        End If
        
        MyBase.Update(gameTime)
    End Sub
    
    Protected Overrides Sub Draw(gameTime As GameTime)
        ' During draw phase, safely raise all scheduled events
        ' Events will be processed in priority order (stable FIFO within same priority)
        MyEvents.EventScheduler.RaiseScheduledEvents()
        
        MyBase.Draw(gameTime)
    End Sub
End Class
```

### Enhanced Async Methods
```vb
' Async event with delay
Await MyEvents.RaiseEventAsync_TemperatureChanged(25.5, withDelaySec:=2.0)

' Async event without delay (backward compatible)
Await MyEvents.RaiseEventAsync_HumidityChanged(65.0)
```

### Advanced Scheduler Features
```vb
' Check how many events are pending
Dim pendingCount = MyEvents.EventScheduler.PendingEventCount

' Clear all scheduled events without raising them (useful for scene transitions)
MyEvents.EventScheduler.ClearScheduledEvents()
```

`ScheduleEventAction` throws `ArgumentNullException` when `eventAction` is `Nothing`.

### Weak Event Example (v1.2.7)
```vb
Partial Public Module GameEvents
    <EnableWeakMulticast>
    Public Event PlayerDied(playerId As Integer)
End Module

' --- In consumer code ---
Dim subscriber As New GameUI
AddHandler GameEvents.PlayerDiedWeak, AddressOf subscriber.OnPlayerDied

' Later, when subscriber is no longer reachable, it can be garbage collected.
subscriber = Nothing
GC.Collect()

GameEvents.RaiseEvent_PlayerDied(playerId)
GameEvents.RaiseEvent_PlayerDiedWeak(playerId)
Await GameEvents.RaiseEventAsync_PlayerDiedWeak(playerId)
GameEvents.ScheduleEvent_PlayerDiedWeak(playerId, withPriority:=10)
```

The generated `WeakMulticastEvent(Of TDelegate)` collection is thread-safe and exposes:

- `AddHandler(handler)` and `RemoveHandler(handler)` for subscription management
- `RaiseEvent(args)` for strongly typed invocation
- `ActiveHandlerCount` for the number of live handlers
- `Clear()` to remove all handlers
- `RemoveDeadHandlers()` to remove handlers whose targets have been collected

### Multi-Module Scheduler Usage (Updated in 1.2.0)
Each module has its own `EventScheduler` property, allowing independent event scheduling:

```vb
' Schedule events in different modules
GameEvents.ScheduleEvent_PlayerDied(playerId, withPriority:=10)
UIEvents.ScheduleEvent_ButtonClicked(buttonName, withPriority:=5)
AudioEvents.ScheduleEvent_SoundPlayed(soundId, withPriority:=3)

' Raise events from each module independently
GameEvents.EventScheduler.RaiseScheduledEvents()
UIEvents.EventScheduler.RaiseScheduledEvents()
AudioEvents.EventScheduler.RaiseScheduledEvents()

' Or check pending events for each module
Dim gameEventsPending = GameEvents.EventScheduler.PendingEventCount
Dim uiEventsPending = UIEvents.EventScheduler.PendingEventCount
```

## Installation
Install via NuGet Package Manager:
```powershell
Install-Package ModuleEventRaiser.Generator
```

Or via .NET CLI:
```bash
dotnet add package ModuleEventRaiser.Generator
```

## License
BSD 3-Clause License. See [LICENSE](LICENSE) file for details.
