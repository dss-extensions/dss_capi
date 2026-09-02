unit Recloser_future;

// ----------------------------------------------------------
// Copyright (c) 2008-2015, Electric Power Research Institute, Inc.
// All rights reserved.
// ----------------------------------------------------------
interface

uses
    Classes,
    Command,
    ControlClass,
    ControlElem,
    CktElement,
    DSSClass,
    CAPI_Types,
    UComplex,
    DSSUcomplex,
    utilities,
    TCC_Curve,
    BaseSwitch,
    Math;

type
{$SCOPEDENUMS ON}
    TRecloserProp = (
        INVALID = 0,
        MonitoredObj = 1,
        MonitoredTerm = 2,
        SwitchedObj = 3,
        SwitchedTerm = 4,
        NumFast = 5,
        PhFastCurve = 6,
        PhSlowCurve = 7,
        GndFastCurve = 8,
        GndSlowCurve = 9,
        PhFastPickup = 10,
        GndFastPickup = 11,
        PhInst = 12,
        GndInst = 13,
        ResetTime = 14,
        Shots = 15,
        RecloseIntervals = 16,
        MechanicalDelay = 17,
        Action = 18,
        TDPhFast = 19,
        TDGndFast = 20,
        TDPhSlow = 21,
        TDGndSlow = 22,
        Normal = 23,
        State = 24,
        SinglePhTrip = 25,
        SinglePhLockout = 26,
        Lock = 27,
        Reset = 28,
        EventLog = 29,
        DebugTrace = 30,
        RatedCurrent = 31,
        InterruptingRating = 32,
        PhaseFast = 33,
        PhaseDelayed = 34,
        GroundFast = 35,
        GroundDelayed = 36,
        PhaseTrip = 37,
        GroundTrip = 38,
        PhSlowPickup = 39,
        GndSlowPickup = 40,
        TDPhDelayed = 41,
        TDGrDelayed = 42,
        Delay = 43,
        PhaseInst = 44,
        GroundInst = 45,
        TDGrFast = 46
    );
    TRecloserPropLegacy = TRecloserProp;
{$SCOPEDENUMS OFF}

    TRecloser_future = class(TControlClass)
    PROTECTED
        TCC_CurveClass: TDSSClass;

        procedure DefineProperties(); override;
    PUBLIC
        constructor Create(dssContext: TDSSContext);
        destructor Destroy; OVERRIDE;

        Function NewObject(const ObjName: String; Activate: Boolean = True): Pointer; OVERRIDE;
    end;

    TRecloserPhaseState = record
        LockedOut: Boolean;
        ArmedForClose: Boolean;
        ArmedForOpen: Boolean;
        PhaseTarget: Boolean;
        OperationCount: Integer;
        Target: String;

        procedure Init();
    end;

    PRecloserPhaseState = ^TRecloserPhaseState;


    TRecloserObj = class(TBaseSwitchObj)
    PUBLIC
        PhSlowCurve,
        GndSlowCurve,
        PhFastCurve,
        GndFastCurve: TTCC_CurveObj;

        // GroundTarget: Boolean;
        CondOffset: Integer; // Offset for monitored terminal
        cBuffer: pComplexArray;    // Complexarray buffer
        phaseState: Array of TRecloserPhaseState;

        ResetTime,
        MechanicalDelay,
        TDGndSlow,
        TDPhSlow,
        TDGndFast,
        TDPhFast,
        PhFastPickup,
        GndFastPickup,
        PhSlowPickup,
        GndSlowPickup,
        PhInst,
        GndInst,
        InterruptingRating: Double;

        SinglePhTrip,
        SinglePhLockout: WordBool;

        RecloseIntervals: pdoubleArray; //TODO: make a fixed-size array
        NumFast,
        NumReclose: Integer;

        constructor Create(ParClass: TDSSClass; const RecloserName: String);
        destructor Destroy; OVERRIDE;
        procedure PropertySideEffects(Idx: Integer; previousIntVal: Integer; setterFlags: TDSSPropertySetterFlags); override;
        procedure MakeLike(OtherPtr: Pointer); override;

        procedure MakePosSequence(); OVERRIDE;  // Make a positive Sequence Model
        procedure RecalcElementData(); OVERRIDE;

        procedure Sample(); OVERRIDE;    // Sample control quantities and set action times in Control Queue
        procedure DoPendingAction(const Code, ProxyHdl: Integer); OVERRIDE;   // Do the action that is pending from last sample

        procedure SetPresentState(ph: Integer; const Value: EControlAction); // Used only when setting through .DSS or API; sync before!
        procedure SyncState(fromObjToCtrl: Boolean = false); override;
    end;

implementation

uses
    DSSClassDefs,
    DSSGlobals,
    Circuit,
    Sysutils,
    StrUtils,
    uCmatrix,
    MathUtil,
    DSSHelper,
    DSSObjectHelper,
    TypInfo;

type
    TObj = TRecloserObj;
    TProp = TRecloserProp;
    TPropLegacy = TRecloserPropLegacy;
    TRecloser = TRecloser_future;
    TPhaseState = TRecloserPhaseState;
    PPhaseState = PRecloserPhaseState;
const
    NumPropsThisClass = Ord(High(TProp));
var
    PropInfo: Pointer = NIL;
    PropInfoLegacy: Pointer = NIL;    
    ActionEnum, StateEnum: TDSSEnum;

procedure TPhaseState.Init();
begin
    LockedOut := false;
    ArmedForClose := false;
    ArmedForOpen := false;
    PhaseTarget := false;
    OperationCount := 1;
    Target := '';
end;

constructor TRecloser.Create(dssContext: TDSSContext);
begin
    if PropInfo = NIL then
    begin
        PropInfo := TypeInfo(TProp);
        PropInfoLegacy := TypeInfo(TPropLegacy);
        ActionEnum := TDSSEnum.Create('Recloser: Action', False, 1, 1, 
            ['Close', 'Open'],
            [ord(CTRL_CLOSE), ord(CTRL_OPEN)]);
        StateEnum := TDSSEnum.Create('Recloser: State', False, 1, 1, 
            ['Closed', 'Open'],
            [ord(CTRL_CLOSE), ord(CTRL_OPEN)]);
    end;

    TCC_CurveClass := GetDSSClassPtr(dssContext, 'TCC_Curve');

    inherited Create(dssContext, RECLOSER_CONTROL, 'Recloser');
    sensitiveToFutureFeatures := True;
end;

destructor TRecloser.Destroy;
begin
    inherited Destroy;
end;

procedure DoReset(obj: TObj);
begin
    // force a reset
    obj.Locked := FALSE;
    obj.Reset();
end;

procedure SetStates(obj: TObj; values: PControlAction; valueCount: Integer; ElementIndex: Integer);
var
    i: Integer;
begin
    if (ElementIndex >= 0) then
    begin
        if (Elementindex <= obj.stateNPhases) then
        begin
            obj.SetPresentState(ElementIndex, values^);
        end;
        Exit;
    end;

    for i := 1 to Min(obj.stateNPhases, valueCount) do
    begin
        obj.SetPresentState(i, values^);
        Inc(values);
    end;
end;

procedure GetStates(obj: TObj; var ResultPtr: PInteger; ResultCount: PAPISize; ElementIndex: Integer);
var
    i: Integer;
    ptr: PInteger;
begin
    obj.SyncState(true);

    if (ElementIndex >= 0) then
    begin
        if (ElementIndex <= obj.stateNPhases) then
        begin
            ResultCount[0] := 1;
            ResultPtr^ := Ord(obj.PresentStates[ElementIndex + 1]);
        end;
        Exit;
    end;

    // Currently assumes proper allocation
    if ResultCount[1] > obj.stateNPhases then
    begin
        obj.DoSimpleMsg('"%s": Unexpected change in property size while reading `State`.', [obj.FullName()], 9893);
        Exit;
    end;

    ResultCount[0] := obj.stateNPhases;
    ptr := ResultPtr;
    for i := 1 to ResultCount[0] do
    begin
        ptr^ := Ord(obj.PresentStates[i]);
        Inc(ptr)
    end;
end;

procedure TRecloser.DefineProperties();
var 
    obj: TObj = NIL; // NIL (0) on purpose
begin
    Numproperties := NumPropsThisClass;
    CountPropertiesAndAllocate();
    PopulatePropertyNames(0, NumPropsThisClass, PropInfo, PropInfoLegacy);

    // enums
    PropertyType[ord(TProp.Action)] := TPropertyType.StringEnumActionProperty;
    PropertyOffset[ord(TProp.Action)] := PtrInt(@BaseSwitch.DoAction); 
    PropertyOffset2[ord(TProp.Action)] := PtrInt(ActionEnum);
    PropertyFlags[ord(TProp.Action)] := [TPropertyFlag.Redundant, TPropertyFlag.Deprecated];
    PropertyRedundantWith[ord(TProp.Action)] := ord(TProp.State);

    PropertyType[ord(TProp.State)] := TPropertyType.MappedStringEnumArrayProperty;
    PropertyReadFunction[ord(TProp.State)] := @GetStates;
    PropertyWriteFunction[ord(TProp.State)] := @SetStates;
    PropertyOffset[ord(TProp.State)] := PtrInt(@obj.PresentStates);
    PropertyOffset2[ord(TProp.State)] := PtrInt(StateEnum);
    PropertyOffset3[ord(TProp.State)] := ptrint(@BaseSwitch.GetStateSize);
    PropertyFlags[ord(TProp.State)] := [TPropertyFlag.SizeIsFunction, TPropertyFlag.AllowBroadcast, TPropertyFlag.AllowBroadcastDSS, TPropertyFlag.ReadByFunction, TPropertyFlag.WriteByFunction];

    PropertyType[ord(TProp.Normal)] := TPropertyType.MappedStringEnumArrayProperty;
    PropertyOffset[ord(TProp.Normal)] := PtrInt(@obj.NormalStates);
    PropertyOffset2[ord(TProp.Normal)] := PtrInt(StateEnum);
    PropertyOffset3[ord(TProp.Normal)] := ptrint(@BaseSwitch.GetStateSize);
    PropertyFlags[ord(TProp.Normal)] := [TPropertyFlag.SizeIsFunction, TPropertyFlag.AllowBroadcast, TPropertyFlag.AllowBroadcastDSS];

    // double arrays/vectors
    PropertyType[ord(TProp.RecloseIntervals)] := TPropertyType.DoubleVArrayProperty;
    PropertyOffset[ord(TProp.RecloseIntervals)] := PtrInt(@obj.RecloseIntervals);
    PropertyOffset2[ord(TProp.RecloseIntervals)] := PtrInt(@obj.NumReclose);
    PropertyOffset3[ord(TProp.RecloseIntervals)] := 4;
    PropertyFlags[ord(TProp.RecloseIntervals)] := [TPropertyFlag.ArrayMaxSize, TPropertyFlag.NonNegative];

    // object properties
    PropertyType[ord(TProp.PhaseFast)] := TPropertyType.DSSObjectReferenceProperty;
    PropertyOffset[ord(TProp.PhaseFast)] := PtrInt(@obj.PhFastCurve);
    PropertyOffset2[ord(TProp.PhaseFast)] := PtrInt(TCC_CurveClass);
    PropertyFlags[ord(TProp.PhaseFast)] := [TPropertyFlag.Redundant, TPropertyFlag.Deprecated, TPropertyFlag.AllowNone, TPropertyFlag.SuppressJSON];
    PropertyRedundantWith[ord(TProp.PhaseFast)] := ord(TProp.PhFastCurve);
    PropertyType[ord(TProp.PhFastCurve)] := TPropertyType.DSSObjectReferenceProperty;
    PropertyOffset[ord(TProp.PhFastCurve)] := PtrInt(@obj.PhFastCurve);
    PropertyOffset2[ord(TProp.PhFastCurve)] := PtrInt(TCC_CurveClass);
    PropertyFlags[ord(TProp.PhFastCurve)] := [TPropertyFlag.AllowNone];

    PropertyType[ord(TProp.PhaseDelayed)] := TPropertyType.DSSObjectReferenceProperty;
    PropertyOffset[ord(TProp.PhaseDelayed)] := PtrInt(@obj.PhSlowCurve);
    PropertyOffset2[ord(TProp.PhaseDelayed)] := PtrInt(TCC_CurveClass);
    PropertyFlags[ord(TProp.PhaseDelayed)] := [TPropertyFlag.Redundant, TPropertyFlag.Deprecated, TPropertyFlag.AllowNone, TPropertyFlag.SuppressJSON];
    PropertyRedundantWith[ord(TProp.PhaseDelayed)] := ord(TProp.PhSlowCurve);
    PropertyType[ord(TProp.PhSlowCurve)] := TPropertyType.DSSObjectReferenceProperty;
    PropertyOffset[ord(TProp.PhSlowCurve)] := PtrInt(@obj.PhSlowCurve);
    PropertyOffset2[ord(TProp.PhSlowCurve)] := PtrInt(TCC_CurveClass);
    PropertyFlags[ord(TProp.PhSlowCurve)] := [TPropertyFlag.AllowNone];

    PropertyType[ord(TProp.GroundFast)] := TPropertyType.DSSObjectReferenceProperty;
    PropertyOffset[ord(TProp.GroundFast)] := PtrInt(@obj.GndFastCurve);
    PropertyOffset2[ord(TProp.GroundFast)] := PtrInt(TCC_CurveClass);
    PropertyFlags[ord(TProp.GroundFast)] := [TPropertyFlag.Redundant, TPropertyFlag.Deprecated, TPropertyFlag.AllowNone, TPropertyFlag.SuppressJSON];
    PropertyRedundantWith[ord(TProp.GroundFast)] := ord(TProp.GndFastCurve);
    PropertyType[ord(TProp.GndFastCurve)] := TPropertyType.DSSObjectReferenceProperty;
    PropertyOffset[ord(TProp.GndFastCurve)] := PtrInt(@obj.GndFastCurve);
    PropertyOffset2[ord(TProp.GndFastCurve)] := PtrInt(TCC_CurveClass);
    PropertyFlags[ord(TProp.GndFastCurve)] := [TPropertyFlag.AllowNone];

    PropertyType[ord(TProp.GroundDelayed)] := TPropertyType.DSSObjectReferenceProperty;
    PropertyOffset[ord(TProp.GroundDelayed)] := PtrInt(@obj.GndSlowCurve);
    PropertyOffset2[ord(TProp.GroundDelayed)] := PtrInt(TCC_CurveClass);
    PropertyFlags[ord(TProp.GroundDelayed)] := [TPropertyFlag.Redundant, TPropertyFlag.Deprecated, TPropertyFlag.AllowNone, TPropertyFlag.SuppressJSON];
    PropertyRedundantWith[ord(TProp.GroundDelayed)] := ord(TProp.GndSlowCurve);
    PropertyType[ord(TProp.GndSlowCurve)] := TPropertyType.DSSObjectReferenceProperty;
    PropertyOffset[ord(TProp.GndSlowCurve)] := PtrInt(@obj.GndSlowCurve);
    PropertyOffset2[ord(TProp.GndSlowCurve)] := PtrInt(TCC_CurveClass);
    PropertyFlags[ord(TProp.GndSlowCurve)] := [TPropertyFlag.AllowNone];

    PropertyType[ord(TProp.MonitoredObj)] := TPropertyType.DSSObjectReferenceProperty;
    PropertyOffset[ord(TProp.MonitoredObj)] := PtrInt(@obj.MonitoredElement);
    PropertyOffset2[ord(TProp.MonitoredObj)] := 0;
    PropertyWriteFunction[ord(TProp.MonitoredObj)] := @SetObjMonitoredElement;
    PropertyFlags[ord(TProp.MonitoredObj)] := [TPropertyFlag.WriteByFunction, TPropertyFlag.Required];
    //[TPropertyFlag.CheckForVar]; // not required for general cktelements

    PropertyType[ord(TProp.SwitchedObj)] := TPropertyType.DSSObjectReferenceProperty;
    PropertyOffset[ord(TProp.SwitchedObj)] := PtrInt(@obj.controlledElement);
    PropertyOffset2[ord(TProp.SwitchedObj)] := 0;
    PropertyWriteFunction[ord(TProp.SwitchedObj)] := @SetObjControlledElement;
    PropertyFlags[ord(TProp.SwitchedObj)] := [TPropertyFlag.WriteByFunction]; 
    //[TPropertyFlag.CheckForVar]; // not required for general cktelements

    // Boolean properties
    PropertyType[ord(TProp.SinglePhTrip)] := TPropertyType.BooleanProperty;
    PropertyOffset[ord(TProp.SinglePhTrip)] := PtrInt(@obj.SinglePhTrip);

    PropertyType[ord(TProp.SinglePhLockout)] := TPropertyType.BooleanProperty;
    PropertyOffset[ord(TProp.SinglePhLockout)] := PtrInt(@obj.SinglePhLockout);

    PropertyType[ord(TProp.Lock)] := TPropertyType.BooleanProperty;
    PropertyOffset[ord(TProp.Lock)] := PtrInt(@obj.Locked);

    PropertyType[ord(TProp.DebugTrace)] := TPropertyType.BooleanProperty;
    PropertyOffset[ord(TProp.DebugTrace)] := PtrInt(@obj.DebugTrace);

    PropertyType[ord(TProp.EventLog)] := TPropertyType.BooleanProperty;
    PropertyOffset[ord(TProp.EventLog)] := PtrInt(@obj.ShowEventLog);

    PropertyType[ord(TProp.Reset)] := TPropertyType.BooleanActionProperty;
    PropertyOffset[ord(TProp.Reset)] := PtrInt(@DoReset);

    // integer properties
    PropertyType[ord(TProp.SwitchedTerm)] := TPropertyType.IntegerProperty;
    PropertyOffset[ord(TProp.SwitchedTerm)] := PtrInt(@obj.ElementTerminal);
    PropertyFlags[ord(TProp.SwitchedTerm)] := [TPropertyFlag.NonNegative, TPropertyFlag.NonZero];

    PropertyType[ord(TProp.MonitoredTerm)] := TPropertyType.IntegerProperty;
    PropertyOffset[ord(TProp.MonitoredTerm)] := PtrInt(@obj.MonitoredElementTerminal);
    PropertyFlags[ord(TProp.MonitoredTerm)] := [TPropertyFlag.NonNegative, TPropertyFlag.NonZero];

    PropertyType[ord(TProp.NumFast)] := TPropertyType.IntegerProperty;
    PropertyOffset[ord(TProp.NumFast)] := PtrInt(@obj.NumFast);
    PropertyFlags[ord(TProp.NumFast)] := [TPropertyFlag.NonNegative];
    
    PropertyType[ord(TProp.Shots)] := TPropertyType.IntegerProperty;
    PropertyOffset[ord(TProp.Shots)] := PtrInt(@obj.NumReclose);
    PropertyFlags[ord(TProp.Shots)] := [TPropertyFlag.NonNegative, TPropertyFlag.NonZero, TPropertyFlag.ValueOffset];
    PropertyValueOffset[ord(TProp.Shots)] := -1;

    // double properties (default type)
    PropertyOffset[ord(TProp.PhaseTrip)] := PtrInt(@obj.PhFastPickup);
    PropertyFlags[ord(TProp.PhaseTrip)] := [TPropertyFlag.Deprecated];
    
    PropertyOffset[ord(TProp.GroundTrip)] := PtrInt(@obj.GndFastPickup);
    PropertyFlags[ord(TProp.GroundTrip)] := [TPropertyFlag.Deprecated];

    PropertyOffset[ord(TProp.GndFastPickup)] := PtrInt(@obj.GndFastPickup);
    PropertyOffset[ord(TProp.PhFastPickup)] := PtrInt(@obj.PhFastPickup);
    PropertyOffset[ord(TProp.GndSlowPickup)] := PtrInt(@obj.GndSlowPickup);
    PropertyOffset[ord(TProp.PhSlowPickup)] := PtrInt(@obj.PhSlowPickup);

    PropertyOffset[ord(TProp.RatedCurrent)] := PtrInt(@obj.RatedCurrent);
    PropertyFlags[ord(TProp.RatedCurrent)] := [TPropertyFlag.Unused, TPropertyFlag.Units_A];

    PropertyOffset[ord(TProp.InterruptingRating)] := PtrInt(@obj.InterruptingRating);
    PropertyFlags[ord(TProp.InterruptingRating)] := [TPropertyFlag.Unused, TPropertyFlag.Units_A];


    PropertyOffset[ord(TProp.PhInst)] := PtrInt(@obj.PhInst);
    PropertyFlags[ord(TProp.PhInst)] := [TPropertyFlag.Units_A];

    PropertyOffset[ord(TProp.PhaseInst)] := PtrInt(@obj.PhInst);
    PropertyFlags[ord(TProp.PhaseInst)] := [TPropertyFlag.Deprecated, TPropertyFlag.Alias];
    PropertyRedundantWith[ord(TProp.PhaseInst)] := ord(TProp.PhInst);
    

    PropertyOffset[ord(TProp.GndInst)] := PtrInt(@obj.GndInst);
    PropertyFlags[ord(TProp.GndInst)] := [TPropertyFlag.Units_A];

    PropertyOffset[ord(TProp.GroundInst)] := PtrInt(@obj.GndInst);
    PropertyFlags[ord(TProp.GroundInst)] := [TPropertyFlag.Deprecated, TPropertyFlag.Alias];
    PropertyRedundantWith[ord(TProp.GroundInst)] := ord(TProp.GndInst);
    

    PropertyOffset[ord(TProp.ResetTime)] := PtrInt(@obj.Resettime);
    PropertyFlags[ord(TProp.ResetTime)] := [TPropertyFlag.Units_s, TPropertyFlag.NonNegative];


    PropertyOffset[ord(TProp.MechanicalDelay)] := PtrInt(@obj.MechanicalDelay);
    PropertyFlags[ord(TProp.MechanicalDelay)] := [TPropertyFlag.Units_s, TPropertyFlag.NonNegative];

    PropertyOffset[ord(TProp.Delay)] := PtrInt(@obj.MechanicalDelay);
    PropertyFlags[ord(TProp.Delay)] := [TPropertyFlag.Deprecated, TPropertyFlag.Alias];
    PropertyRedundantWith[ord(TProp.Delay)] := ord(TProp.MechanicalDelay);


    PropertyOffset[ord(TProp.TDPhFast)] := PtrInt(@obj.TDPhFast);

    PropertyOffset[ord(TProp.TDGndFast)] := PtrInt(@obj.TDGndFast);
    PropertyOffset[ord(TProp.TDGrFast)] := PtrInt(@obj.TDGndFast);
    PropertyFlags[ord(TProp.TDGrFast)] := [TPropertyFlag.Deprecated, TPropertyFlag.Alias];
    PropertyRedundantWith[ord(TProp.TDGrFast)] := ord(TProp.TDGndFast);
    
    PropertyOffset[ord(TProp.TDPhSlow)] := PtrInt(@obj.TDPhSlow);
    PropertyOffset[ord(TProp.TDPhDelayed)] := PtrInt(@obj.TDPhSlow);
    PropertyFlags[ord(TProp.TDPhDelayed)] := [TPropertyFlag.Deprecated, TPropertyFlag.Alias];
    PropertyRedundantWith[ord(TProp.TDPhDelayed)] := ord(TProp.TDPhSlow);
    
    PropertyOffset[ord(TProp.TDGndSlow)] := PtrInt(@obj.TDGndSlow);
    PropertyOffset[ord(TProp.TDGrDelayed)] := PtrInt(@obj.TDGndSlow);
    PropertyFlags[ord(TProp.TDGrDelayed)] := [TPropertyFlag.Deprecated, TPropertyFlag.Alias];
    PropertyRedundantWith[ord(TProp.TDGrDelayed)] := ord(TProp.TDGndSlow);


    ActiveProperty := NumPropsThisClass;
    inherited DefineProperties();
end;

function TRecloser.NewObject(const ObjName: String; Activate: Boolean): Pointer;
var
    obj: TObj;
begin
    obj := TObj.Create(Self, ObjName);
    if Activate then 
        ActiveCircuit.SetActiveCktElement(obj);
    obj.ClassIndex := AddObjectToList(obj, Activate);
    Result := obj;
end;

procedure TRecloserObj.PropertySideEffects(Idx: Integer; previousIntVal: Integer; setterFlags: TDSSPropertySetterFlags);
var
    i: Integer;
begin
    case Idx of
        ord(TProp.MonitoredObj):
            // Default the controlled element to the monitored element
            SetControlledElement(MonitoredElement); //TODO: This can cause unexpected behavior
        ord(TProp.MonitoredTerm):
            ElementTerminal := MonitoredElementTerminal; //TODO: This can cause unexpected behavior
        ord(TProp.Normal):
            NormalStateSet := true;
        ord(TProp.PhaseTrip):
            PhSlowPickup := PhFastPickup;
        ord(TProp.GroundTrip):
            GndSlowPickup := GndFastPickup;
        ord(TProp.Action), ord(TProp.State):
            if not NormalStateSet then
            begin
                NormalStateSet := true;
                for i := 1 to stateNPhases do
                    NormalStates[i] := PresentStates[i];
            end;
    end;
    inherited PropertySideEffects(Idx, previousIntVal, setterFlags);
end;

procedure TRecloserObj.MakeLike(OtherPtr: Pointer);
var
    Other: TObj;
    i: Integer;
begin
    inherited MakeLike(OtherPtr);
    Other := TObj(OtherPtr);
    FNPhases := Other.Fnphases;
    SetNConds(Other.FNConds);

    ElementTerminal := Other.ElementTerminal;
    SetControlledElement(Other.controlledElement);
    SetMonitoredElement(Other.MonitoredElement);
    MonitoredElementTerminal := Other.MonitoredElementTerminal;

    PhSlowCurve := Other.PhSlowCurve;
    GndSlowCurve := Other.GndSlowCurve;
    PhFastCurve := Other.PhFastCurve;
    GndFastCurve := Other.GndFastCurve;
    PhFastPickup := Other.PhFastPickup;
    GndFastPickup := Other.GndFastPickup;
    PhSlowPickup := Other.PhSlowPickup;
    GndSlowPickup := Other.GndSlowPickup;
    PhInst := Other.PhInst;
    GndInst := Other.GndInst;
    ResetTime := Other.ResetTime;
    MechanicalDelay := Other.MechanicalDelay;
    NumReclose := Other.NumReclose;
    NumFast := Other.NumFast;
    SinglePhTrip := Other.SinglePhTrip;
    SinglePhLockout := Other.SinglePhLockout;
    InterruptingRating := Other.InterruptingRating;

    // Already allocated
    for i := 1 to NumReclose do
        RecloseIntervals[i] := Other.RecloseIntervals[i];

    Locked := Other.Locked;

    SyncState(true);
    for i := 0 to stateNPhases do
    begin
        phaseState[i].Init();
    end;

    NormalStateSet := Other.NormalStateSet;
    CondOffset := Other.CondOffset;
    ShowEventLog := Other.ShowEventLog;
end;

constructor TRecloserObj.Create(ParClass: TDSSClass; const RecloserName: String);
var
    i: Integer;
begin
    inherited Create(ParClass, RecloserName);
    DSSObjType := ParClass.DSSClassType;

    SetControlledElement(NIL);
    ElementTerminal := 1;

    MonitoredElementTerminal := 1;
    SetMonitoredElement(NIL);

    PhFastCurve := NIL;
    PhSlowCurve := NIL;
    GndFastCurve := NIL;
    GndSlowCurve := NIL;

    PhFastPickup := 1.0;
    GndFastPickup := 1.0;
    PhInst := 0.0;
    GndInst := 0.0;

    TDGndSlow := 1.0;
    TDPhSlow := 1.0;
    TDGndFast := 1.0;
    TDPhFast := 1.0;

    Resettime := 15.0;
    NumReclose := 3;
    NumFast := 1;

    RecloseIntervals := NIL;
    Reallocmem(RecloseIntervals, SizeOf(Double) * 4); // fixed allocation of 4
    RecloseIntervals[1] := 0.5;
    RecloseIntervals[2] := 2.0;
    RecloseIntervals[3] := 2.0;

    // PresentStates/NormalStates/NormalStateSet/stateNPhases
    // are already initialized on parent class
    SetLength(phaseState, stateNPhases + 1);
    for i := 0 to stateNPhases do
    begin
        phaseState[i].Init();
    end;
    // GroundTarget := FALSE;

    cBuffer := NIL; // Complex buffer

    DSSObjType := ParClass.DSSClassType; //cap_CONTROL;

   //  RecalcElementData();
end;

destructor TRecloserObj.Destroy;
begin
    ReallocMem(RecloseIntervals, 0);
    ReallocMem(cBuffer, 0);
    inherited Destroy;
end;

procedure TRecloserObj.RecalcElementData();
var
    i: Integer;
    prevNPhases: Integer;
begin
    //TODO: still need to warn/error if elements are NIL?

    if MonitoredElement <> NIL then
    begin
        if MonitoredElementTerminal > MonitoredElement.NTerms() then
        begin
            DoErrorMsg(Format(_('Recloser: "%s"'), [Name]),
                Format(_('Terminal no. "%d" does not exist.'), [MonitoredElementTerminal]),
                _('Re-specify terminal no.'), 392);
            Exit;
        end;

        SetNConds(MonitoredElement.NPhases);
        FNphases := MonitoredElement.NPhases;
        Setbus(1, MonitoredElement.GetBus(MonitoredElementTerminal));
        ReAllocMem(cBuffer, SizeOf(Complex) * MonitoredElement.Yorder);
        CondOffset := (MonitoredElementTerminal - 1) * MonitoredElement.NConds();
    end;

    // Check for existence of Controlled Element

    // If previously assigned, reset HasOCPDevice flag in case this is a move
    if (PreviousControlledElement <> controlledElement) and (PreviousControlledElement <> NIL) then
    begin
        Exclude(PreviousControlledElement.Flags, Flg.HasOCPDevice);
        Exclude(PreviousControlledElement.Flags, Flg.HasAutoOCPDevice);
    end;

    if controlledElement = NIL then
    begin
        PreviousControlledElement := NIL;
        Exit;
    end;

    // Both CktElement and monitored element must already exist
    controlledElement.SetActiveTerminalIdx(ElementTerminal);  // Make the 1 st terminal active

    // If the recloser becomes disabled, leave at False
    if FEnabled then
    begin 
        Include(controlledElement.Flags, Flg.HasOCPDevice); // For Reliability calcs
        Include(controlledElement.Flags, Flg.HasAutoOCPDevice); // For Reliability calcs
    end;

    //TODO: remove duplication of state resizing
    prevNPhases := stateNPhases;
    stateNPhases := controlledElement.FNConds;
    if prevNPhases <> stateNPhases then
    begin
        ReAllocMem(PresentStates, stateNPhases * SizeOf(EControlAction));
        ReAllocMem(NormalStates, stateNPhases * SizeOf(EControlAction));
        SetLength(phaseState, stateNPhases + 1);
        for i := prevNPhases + 1 to stateNPhases do
        begin
            phaseState[i].Init();
            if prevNPhases = 0 then
                continue;
            PresentStates[i] := PresentStates[i - 1];
            NormalStates[i] := NormalStates[i - 1];
        end;
    end;

    // Open/Close State of controlled element based on state assigned to the control
    for i := 1 to stateNPhases do
    begin
        if PresentStates[i] = CTRL_CLOSE then
        begin
            controlledElement.SetConductorClosed(i, TRUE);
            phaseState[i].LockedOut := FALSE;
            phaseState[i].OperationCount := 1;
            phaseState[i].ArmedForOpen := FALSE;
            continue;
        end;
        // CTRL_OPEN
        controlledElement.SetConductorClosed(i, FALSE);
        phaseState[i].LockedOut := TRUE;
        phaseState[i].OperationCount := NumReclose + 1;
        phaseState[i].ArmedForClose := FALSE;
    end;

    PreviousControlledElement := controlledElement;
end;

procedure TRecloserObj.MakePosSequence();
begin
    if MonitoredElement <> NIL then
    begin
        FNphases := MonitoredElement.NPhases;
        SetNConds(FNphases);
        Setbus(1, MonitoredElement.GetBus(ElementTerminal));
        // Allocate a buffer bigenough to hold everything from the monitored element
        ReAllocMem(cBuffer, SizeOF(cbuffer[1]) * MonitoredElement.Yorder);
        CondOffset := (ElementTerminal - 1) * MonitoredElement.NConds(); // for speedy sampling
    end;
    inherited;
end;

procedure TRecloserObj.DoPendingAction(const Code, ProxyHdl: Integer);
var
    i, PhIdx: Integer;
    st: PPhaseState;
begin
    if SinglePhTrip then
        PhIdx := ProxyHdl
    else
        PhIdx := 0; // Proxy holds phase information for single-phase trip

    SyncState(true);

    if (PhIdx > stateNPhases) then
    begin
        // Something changed the controlled element, the target phase doesn't exist anymore
        Exit;
    end;

    st := @phaseState[PhIdx];

    controlledElement.SetActiveTerminalIdx(ElementTerminal);  // Set active terminal of CktElement to terminal 1
    case Code of
        Integer(CTRL_OPEN):
        begin
            if SinglePhTrip then
            begin
                if (PresentStates[PhIdx] <> CTRL_CLOSE) or not st.ArmedForOpen then
                    Exit; // Nothing to do / ignore if we became disarmed in meantime

                controlledElement.SetConductorClosed(PhIdx, false);   // Open phase of active terminal
                PresentStates[PhIdx] := CTRL_OPEN;

                if st.OperationCount > NumReclose then
                begin
                    st.LockedOut := true;
                    if SinglePhLockout then
                    begin
                        if ShowEventLog then
                            AppendtoEventLog(FullName(), Format('Phase %d opened on %s (1ph trip) & locked out (1ph lockout)', [PhIdx, st.Target]));
                    end
                    else
                    begin
                        if ShowEventLog then
                            AppendtoEventLog(FullName(), Format('Phase %d opened on %s (1ph trip) & locked out (3ph lockout)', [PhIdx, st.Target])); // 3-Phase Lockout

                        // Lockout other phases
                        for i := 1 to stateNPhases do
                        begin
                            if (i <> PhIdx) and (not phaseState[i].LockedOut) then  // Check LockedOut to skip individual phase that were previously locked out
                            begin
                                controlledElement.SetConductorClosed(i, false);
                                PresentStates[i] := CTRL_OPEN;
                                phaseState[i].LockedOut := true;
                                if phaseState[i].ArmedForOpen then
                                    phaseState[i].ArmedForOpen := false;
                                if ShowEventLog then
                                    AppendtoEventLog(FullName(), Format('Phase %d opened on 3ph lockout (1ph trip) & locked out (3ph lockout)', [i]));
                            end;
                        end;
                    end;
                end
                else
                if ShowEventLog then
                begin
                    AppendtoEventLog(FullName(), Format('Phase %d opened on %s (1ph trip)', [PhIdx, st.Target]));
                end;

                st.ArmedForOpen := false;
                Exit;
            end;

            // 3-Ph Trip
            // Analyze each phase separately as states may not be the same.
            for i := 1 to stateNPhases do
            begin
                if (PresentStates[i] <> CTRL_CLOSE) or not st.ArmedForOpen then
                    continue; // nothing to do / ignore if we became disarmed in meantime

                controlledElement.SetConductorClosed(i, false);   // Open phases of active terminal
                PresentStates[i] := CTRL_OPEN;

                if st.OperationCount > NumReclose then
                begin
                    st.LockedOut := true;
                    if ShowEventLog then
                        AppendtoEventLog(FullName(), Format('Phase %d opened on %s (3ph trip) & locked out (3ph lockout)', [i, st.Target]));
                end
                else
                if ShowEventLog then
                    AppendtoEventLog(FullName(), Format('Phase %d opened on %s (3ph trip)', [i, st.Target]));
            end;
            st.ArmedForOpen := false;
            Exit;
        end;
        Integer(CTRL_CLOSE):
        begin
            if SinglePhTrip then
            begin
                if (PresentStates[PhIdx] <> CTRL_OPEN) or (not st.ArmedForClose) or (st.LockedOut) then
                    Exit;

                controlledElement.SetConductorClosed(PhIdx, true); // Close phase of active terminal
                PresentStates[PhIdx] := CTRL_CLOSE;

                if ShowEventLog then
                    AppendtoEventLog(FullName(), Format('Phase %d closed (1ph reclosing)', [PhIdx]));

                    // Count reclosing operations for each phase on single ph trip
                Inc(st.OperationCount);
                st.ArmedForClose := false;
                Exit;
            end;

            // 3-Ph Trip
            for i := 1 to stateNPhases do
            begin
                // Check LockedOut to skip individual phases that were previously locked out
                if (PresentStates[i] = CTRL_OPEN) and st.ArmedForClose and (not phaseState[i].LockedOut) and (not st.LockedOut) then
                begin
                    controlledElement.SetConductorClosed(i, true); // Close phases of active terminal
                    PresentStates[i] := CTRL_CLOSE;
                    if ShowEventLog then
                        AppendtoEventLog(FullName(), Format('Phase %d closed (3ph reclosing)', [i]));
                end;
            end;
            st.ArmedForClose := false;
            Inc(st.OperationCount);
            Exit;
        end;
        Integer(CTRL_RESET):
        begin
            if SinglePhTrip then
            begin
                if (PresentStates[PhIdx] = CTRL_CLOSE) and (not st.ArmedForOpen) then
                begin
                    // Don't reset if we just rearmed
                    st.OperationCount := 1;
                    if ShowEventLog then
                        AppendtoEventLog(FullName(), Format('Phase %d reset (1ph reset)', [PhIdx]));
                end;
                Exit;
            end;

            // 3-Ph Trip
            for i := 1 to stateNPhases do
            begin
                if PresentStates[i] <> CTRL_CLOSE then
                    continue;

                if not st.ArmedForOpen then // Don't reset if we just rearmed
                begin
                    st.OperationCount := 1;
                    if ShowEventLog then
                        AppendtoEventLog(FullName(), 'Phase ALL reset (3ph reset)');
                end;
                Break; // no need to loop at all closed phases
            end;
        end;
    end;
end;

procedure TRecloserObj.Sample();
var
    i: Integer;
    cmag: Double;
    Csum: Complex;
    MaxOperatingCount: Integer;

    GroundCurve, PhaseCurve: TTCC_CurveObj;
    Groundtime, PhaseTime, TripTime, TimeTest: Double;
    TDPhase, TDGround: Double;
    PhaseCurveType, GroundCurveType: String;
    PhaseCurveMultiplier, GroundCurveMultiplier: Double;

    st: PPhaseState;
begin
    // Check state of phases of active terminal as they could have changed through other mechanisms
    SyncState(true);

    if MonitoredElement = NIL then
    begin
        DoSimpleMsg('Required property MonitoredObj is not defined for "%s".', [FullName()], 9894);
        DSS.SetSolutionAbort(true);
        Exit;
    end;
    MonitoredElement.GetCurrents(cBuffer);

    if DebugTrace then
    begin
        AppendtoEventLog('Debug Sample: ' + FullName(), Format('PresentState: %s ', [PropertyValue(ord(TProp.State))]));
    end;

    for i := stateNPhases downto 1 do
    begin
        if PresentStates[i] = CTRL_CLOSE then
            Break; // Continue sampling if at least one phase is closed.
        if i = 1 then
            Exit;  // Exit sampling if none of the phases is closed.
    end;

    // Identify number of operations to pick appropriate curve.
    // Pending to identify phase to trip for ground element when considering single-phase tripping as in modern microprocessed relays.
    MaxOperatingCount := -1;
    if SinglePhTrip then
    begin
        for i := 1 to stateNPhases do
        begin
            if phaseState[i].LockedOut then
                continue; // Skip locked out phases (includes phases that have been manually opened).

            MaxOperatingCount := Max(MaxOperatingCount, phaseState[i].OperationCount);
        end;
    end
    else
    begin
        MaxOperatingCount := phaseState[0].OperationCount;
    end;

    if MaxOperatingCount > NumFast then
    begin
        GroundCurve := GndSlowCurve;
        TDGround := TDGndSlow;
        GroundCurveType := 'Slow';
        GroundCurveMultiplier := GndSlowPickup;
    end
    else
    begin
        GroundCurve := GndFastCurve;
        TDGround := TDGndFast;
        GroundCurveType := 'Fast';
        GroundCurveMultiplier := GndFastPickup;
    end;

    GroundTime := -1.0;

    // Check Ground Trip, if any
    if GroundCurve <> nil then
    begin
        Csum := 0;
        for i := (1 + CondOffset) to (Fnphases + CondOffset) do
            Csum += cBuffer[i];
        Cmag := Cabs(Csum);
        if (GndInst > 0.0) and (Cmag >= GndInst) and (MaxOperatingCount = 1) then
        begin
            GroundTime := 0.01; // Inst trip on first operation
            if DebugTrace then
                AppendToEventLog('Debug Sample: ' + FullName(), Format('Gnd Instantaneous Trip: Mag=%.3g, Time=%.3g', [Cmag, GroundTime]));
        end
        else
        begin
            GroundTime := TDGround * GroundCurve.GetTCCTime(Cmag / GroundCurveMultiplier);
            if (GroundTime > 0.0) and DebugTrace then
                AppendToEventLog('Debug Sample: ' + FullName(), Format('Gnd %s Curve Trip: Mag=%.3g, Time=%.3g', [GroundCurveType, Cmag / GroundCurveMultiplier, GroundTime]));
        end;
    end;

    if Groundtime > 0.0 then
    begin
        // If GroundTime > 0 then we have a ground trip
        // GroundTarget := true;
    end;

    if SinglePhTrip then
    begin
        for i := 1 to stateNPhases do
        begin
            if PresentStates[i] <> CTRL_CLOSE then
                Continue;

            st := @phaseState[i];

            if Groundtime > 0.0 then
                TripTime := GroundTime
            else
                TripTime := -1.0;  // initialize trip time for this phase.

            if st.OperationCount > NumFast then
            begin
                PhaseCurve := PhSlowCurve;
                TDPhase := TDPhSlow;
                PhaseCurveType := 'Slow';
                PhaseCurveMultiplier := PhSlowPickup;
            end
            else
            begin
                PhaseCurve := PhFastCurve;
                TDPhase := TDPhFast;
                PhaseCurveType := 'Fast';
                PhaseCurveMultiplier := PhFastPickup;
            end;

            PhaseTime := -1.0; // No trip

            // Check Phase Trip, if any -- Check current at i phase of monitored element
            if PhaseCurve <> nil then
            begin
                Cmag := Cabs(cBuffer[i + CondOffset]);

                if (PhInst > 0.0) and (Cmag >= PhInst) and (st.OperationCount = 1) then
                begin
                    PhaseTime := 0.01;  // Inst trip on first operation
                    if DebugTrace then
                        AppendToEventLog('Debug Sample: ' + FullName(), Format('Ph Instantaneous (1-Phase) Trip: Phase=%d, Mag=%.3g, Time=%.3g', [i, Cmag, PhaseTime]));
                end
                else
                begin
                    TimeTest := TDPhase * PhaseCurve.GetTCCTime(Cmag / PhaseCurveMultiplier);
                    if TimeTest > 0.0 then
                    begin
                        PhaseTime := TimeTest;
                        if DebugTrace then
                            AppendToEventLog('Debug Sample: ' + FullName(), Format('Ph %s (1-Phase) Trip: Phase=%d, Mag=%.3g, Time=%.3g', [PhaseCurveType, i, Cmag / PhaseCurveMultiplier, PhaseTime]));
                    end;
                end;
            end;

             // If PhaseTime > 0 then we have a phase trip
            if PhaseTime > 0.0 then
            begin
                st.PhaseTarget := true;
                if TripTime > 0.0 then
                    TripTime := Min(TripTime, Phasetime)
                else
                    TripTime := PhaseTime;
            end;

            if TripTime > 0.0 then
            begin
                if not st.ArmedForOpen then
                begin
                    // Then arm for an open operation
                    st.Target := '';
                    if TripTime = Groundtime then
                    begin
                        if Abs(Groundtime - 0.01) < EPSILON then
                            st.Target := 'Gnd Instantaneous'
                        else
                            st.Target := Format('Ground %s', [GroundCurveType]);
                    end;
                    if TripTime = Phasetime then
                    begin
                        if st.Target <> '' then
                            st.Target += ' + ';

                        if Abs(PhaseTime - 0.01) < EPSILON then
                            st.Target += 'Ph Instantaneous'
                        else
                            st.Target += Format('Ph %s', [PhaseCurveType]);
                    end;

                    ActiveCircuit.ControlQueue.Push(TripTime + MechanicalDelay, CTRL_OPEN, i, Self);
                    if st.OperationCount <= NumReclose then
                        ActiveCircuit.ControlQueue.Push(TripTime + MechanicalDelay + RecloseIntervals[st.OperationCount], CTRL_CLOSE, i, Self);
                    st.ArmedForOpen := true;
                    st.ArmedForClose := true;
                end;
            end
            else
            begin
                if st.ArmedForOpen then
                begin
                    // If current dropped below pickup, disarm trip and set for reset
                    ActiveCircuit.ControlQueue.Push(ResetTime, CTRL_RESET, i, Self);
                    st.ArmedForOpen := false;
                    st.ArmedForClose := false;
                    // GroundTarget := false;
                    st.PhaseTarget := false;
                end;
            end;
        end;
        Exit;
    end;

    // 3-Phase Trip
    st := @phaseState[0];

    if MaxOperatingCount > NumFast then
    begin
        PhaseCurve := PhSlowCurve;
        TDPhase := TDPhSlow;
        PhaseCurveType := 'Slow';
        PhaseCurveMultiplier := PhSlowPickup;
    end
    else
    begin
        PhaseCurve := PhFastCurve;
        TDPhase := TDPhFast;
        PhaseCurveType := 'Fast';
        PhaseCurveMultiplier := PhFastPickup;
    end;

    if Groundtime > 0.0 then
        TripTime := GroundTime
    else
        TripTime := -1.0; // initialize trip time

    PhaseTime := -1.0;

    // Check Phase Trip, if any
    if PhaseCurve <> nil then
    begin
        for i := (1 + CondOffset) to (Fnphases + CondOffset) do
        begin
            Cmag := Cabs(cBuffer[i]);

            if (PhInst > 0.0) and (Cmag >= PhInst) and (st.OperationCount = 1) then
            begin
                PhaseTime := 0.01; // Inst trip on first operation
                if DebugTrace then
                    AppendToEventLog('Debug Sample: ' + FullName(), Format('Ph Instantaneous (3-Phase) Trip: Phase=%d, Mag=%.3g, Time=%.3g', [i - CondOffset, Cmag, PhaseTime]));

                Break; // if Inst, no sense checking other phases
            end
            else
            begin
                TimeTest := TDPhase * PhaseCurve.GetTCCTime(Cmag / PhaseCurveMultiplier);
                if (TimeTest > 0.0) then
                begin
                    if DebugTrace then
                        AppendToEventLog('Debug Sample: ' + FullName(), Format(
                            'Ph %s (3-Phase) Trip: Phase=%d, Mag=%.3g, Time=%.3g', 
                            [StrUtils.IfThen(PhaseCurve = PhFastCurve, 'Fast', 'Slow'), i - CondOffset, Cmag / PhaseCurveMultiplier, TimeTest]
                        ));

                    if Phasetime < 0.0 then
                        PhaseTime := TimeTest
                    else
                        PhaseTime := Min(PhaseTime, TimeTest);
                end;
            end;

        end;
    end;

    // If PhaseTime > 0 then we have a phase trip
    if PhaseTime > 0.0 then
    begin
        st.PhaseTarget := true;
        if TripTime > 0.0 then
            TripTime := Min(TripTime, Phasetime)
        else
            TripTime := PhaseTime;
    end;

    if TripTime > 0.0 then
    begin
        if not st.ArmedForOpen then
        // Then arm for an open operation
        begin
            st.Target := '';
            if TripTime = Groundtime then
            begin
                if Abs(Groundtime - 0.01) < EPSILON then
                    st.Target := 'Gnd Instantaneous'
                else
                    st.Target := Format('Ground %s', [GroundCurveType]);
            end;
            if TripTime = Phasetime then
            begin
                if st.Target <> '' then
                    st.Target += ' + ';
                if Abs(PhaseTime - 0.01) < EPSILON then
                    st.Target += 'Ph Instantaneous'
                else
                    st.Target += Format('Ph %s', [PhaseCurveType]);
            end;

            ActiveCircuit.ControlQueue.Push(TripTime + MechanicalDelay, CTRL_OPEN, 0, Self);
            if MaxOperatingCount <= NumReclose then
                ActiveCircuit.ControlQueue.Push(TripTime + MechanicalDelay + RecloseIntervals[MaxOperatingCount], CTRL_CLOSE, 0, Self);
            st.ArmedForOpen := true;
            st.ArmedForClose := true;
        end;
        Exit;
    end;

    if st.ArmedForOpen then
    // If current dropped below pickup, disarm trip and set for reset
    begin
        ActiveCircuit.ControlQueue.Push(ResetTime, CTRL_RESET, 0, Self);
        st.ArmedForOpen := false;
        st.ArmedForClose := false;
        // GroundTarget := false;
        st.PhaseTarget := false;
    end;
end;

Procedure TRecloserObj.SetPresentState(ph: Integer; const Value: EControlAction);
var
    st: PPhaseState;
begin
    if (ph <= 0) or (ph > stateNPhases) then
        Exit;

    if PresentStates[ph] = Value then
        Exit;

    st := @phaseState[ph];

    PresentStates[ph] := Value;

    if controlledElement = NIL then
        Exit;

    controlledElement.SetActiveTerminalIdx(ElementTerminal);
    if Value = CTRL_OPEN then
    begin
        controlledElement.SetConductorClosed(0, FALSE);
        st.LockedOut := TRUE;
        st.OperationCount := NumReclose + 1;
        st.ArmedForClose := FALSE;
        Exit;
    end;

    // Value = CTRL_CLOSE
    controlledElement.SetConductorClosed(0, TRUE);
    st.LockedOut := FALSE;
    st.OperationCount := 1;
    st.ArmedForOpen := FALSE;
end;

procedure TRecloserObj.SyncState(fromObjToCtrl: Boolean = false);
var
    i: Integer;
    prevNPhases: Integer;
begin
    prevNPhases := stateNPhases;

    inherited SyncState(fromObjToCtrl);

    if prevNPhases = stateNPhases then
        Exit;

    // Resize out extra structures
    SetLength(phaseState, stateNPhases + 1);

    if prevNPhases > stateNPhases then
        Exit;

    for i := prevNPhases + 1 to stateNPhases do
        phaseState[i].Init();        
end;

initialization
    PropInfo := NIL;
finalization        
    ActionEnum.Free;
    StateEnum.Free;
end.
