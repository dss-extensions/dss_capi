unit Relay_future;

// ----------------------------------------------------------
// Copyright (c) 2008-2015, Electric Power Research Institute, Inc.
// All rights reserved.
// ----------------------------------------------------------

//  A Relay is a control element that is connected to a terminal of a
//  circuit element and controls the switches in the same or another terminal.
//
//  The control is usually placed in the
//  terminal of a line or transformer, but it could be any element
//

interface

uses
    Classes,
    Command,
    ControlClass,
    ControlElem,
    CktElement,
    BaseSwitch,
    DSSClass,
    CAPI_Types,
    UComplex,
    DSSUcomplex,
    utilities,
    TCC_Curve,
    Math;

type
{$SCOPEDENUMS ON}
    TRelayPropLegacy = (
        INVALID = 0,
        MonitoredObj = 1,
        MonitoredTerm = 2,
        SwitchedObj = 3,
        SwitchedTerm = 4,
        typ = 5,
        PhCurve = 6,
        OC_GndCurve = 7,
        PhPickup = 8,
        OC_GndPickup = 9,
        TDPh = 10, // 28
        OC_TDGnd = 11, // 29
        PhInst = 12, // 10
        OC_GndInst = 13, // 11
        ResetTime = 14, // 12
        Shots = 15, // 13
        RecloseIntervals = 16, // 14
        DefiniteTimeDelay = 17, // 24
        Voltage_OVCurve = 18, // 15
        Voltage_UVCurve = 19, // 16
        kvbase = 20, // 17
        __47pctPickup = 21, // 25
        __46BaseAmps = 22, // 23
        __46pctPickup = 23, // 21
        __46isqt = 24, // 22
        Generic_Variable = 25, // 20
        Generic_OverTrip = 26,
        Generic_UnderTrip = 27,
        MechanicalDelay = 28, // 18
        Action = 29, // 19
        Z1mag = 30,
        Z1ang = 31,
        Z0mag = 32,
        Z0ang = 33,
        Mphase = 34,
        Mground = 35,
        EventLog = 36,
        DebugTrace = 37,
        DistReverse = 38,
        Normal = 39,
        State = 40,
        DOC_TiltAngleLow = 41,
        DOC_TiltAngleHigh = 42,
        DOC_TripSettingLow = 43,
        DOC_TripSettingHigh = 44,
        DOC_TripSettingMag = 45,
        DOC_DelayInner = 46,
        DOC_PhaseCurveInner = 47,
        DOC_PhaseTripInner = 48,
        DOC_TDPhaseInner = 49,
        DOC_P1Blocking = 50,
        SinglePhTrip = 51,
        SinglePhLockout = 52,
        Lock = 53,
        Reset = 54,
        RatedCurrent = 55,
        InterruptingRating = 56,
        // Deprecated properties
        Breakertime = 57,
        Delay = 58,
        GroundCurve = 59,
        GroundTrip = 60,
        GroundInst = 61,
        TDGround = 62,
        Phasecurve = 63,
        PhaseTrip = 64,
        PhaseInst = 65,
        TDPhase = 66,
        overtrip = 67,
        undertrip = 68,
        Variable = 69,
        Overvoltcurve = 70,
        Undervoltcurve = 71
    );
    TRelayProp = (
        INVALID = 0,
        MonitoredObj = 1,
        MonitoredTerm = 2,
        SwitchedObj = 3,
        SwitchedTerm = 4,
        typ = 5,
        PhCurve = 6,
        OC_GndCurve = 7,
        PhPickup = 8,
        OC_GndPickup = 9,
        TDPh = 10, // 28
        OC_TDGnd = 11, // 29
        PhInst = 12, // 10
        OC_GndInst = 13, // 11
        ResetTime = 14, // 12
        Shots = 15, // 13
        RecloseIntervals = 16, // 14
        DefiniteTimeDelay = 17, // 24
        Voltage_OVCurve = 18, // 15
        Voltage_UVCurve = 19, // 16
        kVBase = 20, // 17
        __47pctPickup = 21, // 25
        __46BaseAmps = 22, // 23
        __46pctPickup = 23, // 21
        __46isqt = 24, // 22
        Generic_Variable = 25, // 20
        Generic_OverTrip = 26,
        Generic_UnderTrip = 27,
        MechanicalDelay = 28, // 18
        Action = 29, // 19
        Z1Mag = 30,
        Z1Ang = 31,
        Z0Mag = 32,
        Z0Ang = 33,
        MPhase = 34,
        MGround = 35,
        EventLog = 36,
        DebugTrace = 37,
        DistReverse = 38,
        Normal = 39,
        State = 40,
        DOC_TiltAngleLow = 41,
        DOC_TiltAngleHigh = 42,
        DOC_TripSettingLow = 43,
        DOC_TripSettingHigh = 44,
        DOC_TripSettingMag = 45,
        DOC_DelayInner = 46,
        DOC_PhaseCurveInner = 47,
        DOC_PhaseTripInner = 48,
        DOC_TDPhaseInner = 49,
        DOC_P1Blocking = 50,
        SinglePhTrip = 51,
        SinglePhLockout = 52,
        Lock = 53,
        Reset = 54,
        RatedCurrent = 55,
        InterruptingRating = 56,
        // Deprecated properties
        BreakerTime = 57,
        Delay = 58,
        GroundCurve = 59,
        GroundTrip = 60,
        GroundInst = 61,
        TDGround = 62,
        PhaseCurve = 63,
        PhaseTrip = 64,
        PhaseInst = 65,
        TDPhase = 66,
        Overtrip = 67,
        Undertrip = 68,
        Variable = 69,
        OvervoltCurve = 70,
        UndervoltCurve = 71        
    );
{$SCOPEDENUMS OFF}
{$PUSH}
{$SCOPEDENUMS ON}
{$Z4} // keep enums as int32 values
    TRelayType = (
        Current = 0,  // Default
        Voltage = 1,
        RevPower = 3,
        NegCurrent = 4,
        NegVoltage = 5,
        Generic = 6, // Use this for frequency, etc.  Generic over/under relay
        Distance = 7,
        TD21 = 8,
        DOC = 9
    );
{$SCOPEDENUMS OFF}
{$POP}

    TRelay_future = class(TControlClass)
    PROTECTED
        procedure DefineProperties(); override;
    PUBLIC
        constructor Create(dssContext: TDSSContext);
        destructor Destroy; OVERRIDE;

        Function NewObject(const ObjName: String; Activate: Boolean = True): Pointer; OVERRIDE;
    end;

    TRelayPhaseState = record
        LockedOut: Boolean;
        ArmedForClose: Boolean;
        ArmedForOpen: Boolean;
        ArmedForReset: Boolean;
        PhaseTarget: Boolean;
        OperationCount: Integer;
        Target: String;

        procedure Init();
    end;

    PRelayPhaseState = ^TRelayPhaseState;

    TRelayObj = class(TBaseSwitchObj)
    PUBLIC
        ControlType: TRelayType;
        IdxMultiPh: Integer;
        phaseState: Array of TRelayPhaseState;

        // OverCurrent Relay
        PhCurve,
        GndCurve: TTCC_CurveObj;

        PhPickup,
        GndPickup,
        PhInst,
        GndInst: Double;

        RecloseIntervals: PDoubleArray;
        NumReclose: Integer;

        ResetTime,
        DefiniteTimeDelay,
        MechanicalDelay,
        TDPh, TDGnd: Double;

        // over/Under Voltage Relay
        OVcurve,                 // Curves assumed in per unit of base voltage
        UVCurve: TTCC_CurveObj;

        Vbase,   // line-neut volts base
        kVBase: Double;

        // 46 Relay  Neg Seq Current
        PickupAmps46,
        PctPickup46,
        BaseAmps46,
        Isqt46: Double;

        // 47 Relay
        PickupVolts47,
        PctPickup47: Double;

        // Distance Relay
        Z1Mag,
        Z1Ang,
        Z0Mag,
        Z0Ang,
        Mphase,
        Mground: Double;
        Dist_Z1,
        Dist_Z0,
        Dist_K0: Complex;
        Dist_Reverse: LongBool;

        // TD21 Relay
        td21_i, // present ring buffer index into td21_h
        td21_next, // index to one cycle back, and next write location
        td21_pt: Integer; // number of time samples in td21_h
        td21_stride: Integer; // length of a time sample in td21_h
        td21_quiet: Integer; // wait this many samples after an operation
        td21_h: pComplexArray; // VI history pts, vi, phases
        td21_Uref: pComplexArray; // reference (pre-fault) voltages
        td21_dV: pComplexArray; // incremental voltages
        td21_dI: pComplexArray; // incremental currents

        // Directional Overcurrent Relay
        DOC_TiltAngleLow,  // Tilt angle for low-current trip line
        DOC_TiltAngleHigh,  // Tilt angle for high-current trip line
        DOC_TripSetLow,  // Trip setting for low-current trip line
        DOC_TripSetHigh,  // Trip setting for high-current trip line
        DOC_TripSetMag,  // Current magnitude trip setting (define a circle for the relay characteristics)
        DOC_DelayInner,  // Delay for trip in inner region of the DOC characteristic
        DOC_PhaseTripInner, // Multiplier for TCC Curve for tripping in inner region of the DOC characteristic
        DOC_TDPhaseInner: Double;  // Time Dial for DOC_PhaseTripInner
        DOC_P1Blocking: LongBool; // Block trip if there is no net balanced reverse active power
        DOC_PhaseCurveInner: TTCC_CurveObj;  // TCC Curve for tripping in inner zone of the DOC characteristic

        // Generic Relay
        OverTrip,
        UnderTrip: Double;

        // GroundTarget,
        SinglePhTrip,
        SinglePhLockout: LongBool;

        NextTriptime: Double;
        LastEventHandle: Integer;

        CondOffset: Integer; // Offset for monitored terminal

        cBuffer: pComplexArray; // Complexarray buffer for an operating quantity
        cvBuffer: pComplexArray; // for distance and td21 voltages, using cBuffer for the currents

        InterruptingRating: Double;

        procedure OvercurrentLogic();
        procedure VoltageLogic();
        procedure RevPowerLogic();
        procedure NegSeq46Logic();
        procedure NegSeq47Logic();
        procedure GenericLogic();
        procedure DistanceLogic();
        procedure TD21Logic();
        procedure DirectionalOvercurrentLogic();
        function GetControlPower(): Complex;

        constructor Create(ParClass: TDSSClass; const RelayName: String);
        destructor Destroy; OVERRIDE;
        procedure PropertySideEffects(Idx: Integer; previousIntVal: Integer; setterFlags: TDSSPropertySetterFlags); override;
        procedure MakeLike(OtherPtr: Pointer); override;
        procedure MakePosSequence(); OVERRIDE;  // Make a positive Sequence Model
        procedure RecalcElementData(); OVERRIDE;
        procedure Sample(); OVERRIDE;    // Sample control quantities and set action times in Control Queue
        procedure DoPendingAction(const Code, ProxyHdl: Integer); OVERRIDE;   // Do the action that is pending from last sample
        procedure Reset(); OVERRIDE;  // Reset to initial defined state
        procedure SetPresentState(ph: Integer; Value: EControlAction); // Used only when setting through .DSS or API; sync before!
        procedure SyncState(fromObjToCtrl: Boolean = false); override;
    end;

implementation

uses
    DSSClassDefs,
    DSSGlobals,
    Circuit,
    PCElement,
    Sysutils,
    uCmatrix,
    MathUtil,
    DSSHelper,
    DSSObjectHelper,
    TypInfo;

type
    TObj = TRelayObj;
    TProp = TRelayProp;
    TPropLegacy = TRelayPropLegacy;
    TRelay = TRelay_future;
    TPhaseState = TRelayPhaseState;
    PPhaseState = PRelayPhaseState;

const
    NumPropsThisClass = Ord(High(TProp));
    MIN_DISTANCE_REACTANCE = -1.0e-8; // allow near-bolted faults to be detected
var
    PropInfo: Pointer = NIL;
    PropInfoLegacy: Pointer = NIL;    
    ActionEnum, StateEnum: TDSSEnum;
    RelayTypeEnum : TDSSEnum;

procedure TPhaseState.Init();
begin
    LockedOut := false;
    ArmedForClose := false;
    ArmedForOpen := false;
    ArmedForReset := false;
    PhaseTarget := false;
    OperationCount := 1;
    Target := '';
end;

constructor TRelay.Create(dssContext: TDSSContext);
begin
    if PropInfo = NIL then
    begin
        PropInfo := TypeInfo(TProp);
        PropInfoLegacy := TypeInfo(TPropLegacy);
        RelayTypeEnum := TDSSEnum.Create('Relay: Type', False, 1, 2, 
            ['Current', 'Voltage', 'ReversePower', '46', '47', 'Generic', 'Distance', 'TD21', 'DOC'], 
            [0, 1, 3, 4, 5, 6, 7, 8, 9],
            ['Current', 'Voltage', 'ReversePower', 'F46', 'F47', 'Generic', 'Distance', 'TD21', 'DOC'] 
        );
        RelayTypeEnum.AltNamesValid := false;
        RelayTypeEnum.DefaultValue := 0;
        ActionEnum := TDSSEnum.Create('Relay: Action', False, 1, 1, 
            ['Close', 'Open'], 
            [ord(CTRL_CLOSE), ord(CTRL_OPEN)]);
        StateEnum := TDSSEnum.Create('Relay: State', False, 1, 1, 
            ['Closed', 'Open'], 
            [ord(CTRL_CLOSE), ord(CTRL_OPEN)]);
    end;
    inherited Create(dssContext, RELAY_CONTROL, 'Relay');
    sensitiveToFutureFeatures := True;
end;

destructor TRelay.Destroy;
begin
    inherited Destroy;
end;

procedure DoReset(obj: TObj);
begin
    obj.Locked := false;
    obj.Reset();
end;

procedure DoAction(obj: TObj; action: EControlAction);
var
    i: Integer;
begin
    obj.SyncState(true);

    for i := 1 to obj.stateNPhases do
        obj.SetPresentState(i, action);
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
        if (Elementindex <= obj.stateNPhases) then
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

procedure TRelay.DefineProperties();
var 
    obj: TObj = NIL; // NIL (0) on purpose
    TCC_CurveClass: TDSSClass;
begin
    TCC_CurveClass := GetDSSClassPtr(DSS, 'TCC_Curve');

    Numproperties := NumPropsThisClass;
    CountPropertiesAndAllocate();
    PopulatePropertyNames(0, NumPropsThisClass, PropInfo, PropInfoLegacy);
    PropertyNameJSON[ord(TProp.__47pctPickup)] := 'F47pctPickup'; // F for "function"
    PropertyNameJSON[ord(TProp.__46BaseAmps)] := 'F46BaseAmps';
    PropertyNameJSON[ord(TProp.__46pctPickup)] := 'F46pctPickup';
    PropertyNameJSON[ord(TProp.__46isqt)] := 'F46isqt';

    // enums
    PropertyType[ord(TProp.typ)] := TPropertyType.MappedStringEnumProperty;
    PropertyOffset[ord(TProp.typ)] := PtrInt(@obj.ControlType);
    PropertyOffset2[ord(TProp.typ)] := PtrInt(RelayTypeEnum);

    PropertyType[ord(TProp.Action)] := TPropertyType.StringEnumActionProperty;
    PropertyOffset[ord(TProp.Action)] := PtrInt(@DoAction);
    PropertyOffset2[ord(TProp.Action)] := PtrInt(ActionEnum);
    PropertyFlags[ord(TProp.Action)] := [TPropertyFlag.Redundant];
    PropertyRedundantWith[ord(TProp.Action)] := ord(TProp.State);
    
    PropertyType[ord(TProp.State)] := TPropertyType.MappedStringEnumArrayProperty;
    PropertyReadFunction[ord(TProp.State)] := @GetStates;
    PropertyWriteFunction[ord(TProp.State)] := @SetStates;
    PropertyOffset[ord(TProp.State)] := PtrInt(@obj.PresentStates);
    PropertyOffset2[ord(TProp.State)] := PtrInt(StateEnum);
    PropertyOffset3[ord(TProp.State)] := PtrInt(@BaseSwitch.GetStateSize);
    PropertyFlags[ord(TProp.State)] := [TPropertyFlag.SizeIsFunction, TPropertyFlag.AllowBroadcast, TPropertyFlag.AllowBroadcastDSS, TPropertyFlag.ReadByFunction, TPropertyFlag.WriteByFunction];

    PropertyType[ord(TProp.Normal)] := TPropertyType.MappedStringEnumArrayProperty;
    PropertyOffset[ord(TProp.Normal)] := PtrInt(@obj.NormalStates);
    PropertyOffset2[ord(TProp.Normal)] := PtrInt(StateEnum);
    PropertyOffset3[ord(TProp.Normal)] := PtrInt(@BaseSwitch.GetStateSize);
    PropertyFlags[ord(TProp.Normal)] := [TPropertyFlag.SizeIsFunction, TPropertyFlag.AllowBroadcast, TPropertyFlag.AllowBroadcastDSS];

    // double arrays/vectors
    PropertyType[ord(TProp.RecloseIntervals)] := TPropertyType.DoubleVArrayProperty;
    PropertyOffset[ord(TProp.RecloseIntervals)] := PtrInt(@obj.RecloseIntervals);
    PropertyOffset2[ord(TProp.RecloseIntervals)] := PtrInt(@obj.NumReclose);
    PropertyOffset3[ord(TProp.RecloseIntervals)] := 4;
    PropertyFlags[ord(TProp.RecloseIntervals)] := [TPropertyFlag.AllowNone, TPropertyFlag.ArrayMaxSize, TPropertyFlag.NonNegative];

    // object properties
    PropertyType[ord(TProp.PhCurve)] := TPropertyType.DSSObjectReferenceProperty;
    PropertyOffset[ord(TProp.PhCurve)] := PtrInt(@obj.PhCurve);
    PropertyOffset2[ord(TProp.PhCurve)] := PtrInt(TCC_CurveClass);
    PropertyFlags[ord(TProp.PhCurve)] := [TPropertyFlag.AllowNone];

    PropertyType[ord(TProp.OC_GndCurve)] := TPropertyType.DSSObjectReferenceProperty;
    PropertyOffset[ord(TProp.OC_GndCurve)] := PtrInt(@obj.GndCurve);
    PropertyOffset2[ord(TProp.OC_GndCurve)] := PtrInt(TCC_CurveClass);
    PropertyFlags[ord(TProp.OC_GndCurve)] := [TPropertyFlag.AllowNone];

    PropertyType[ord(TProp.Voltage_OVCurve)] := TPropertyType.DSSObjectReferenceProperty;
    PropertyOffset[ord(TProp.Voltage_OVCurve)] := PtrInt(@obj.OVCurve);
    PropertyOffset2[ord(TProp.Voltage_OVCurve)] := PtrInt(TCC_CurveClass);
    PropertyFlags[ord(TProp.Voltage_OVCurve)] := [TPropertyFlag.AllowNone];

    PropertyType[ord(TProp.Voltage_UVCurve)] := TPropertyType.DSSObjectReferenceProperty;
    PropertyOffset[ord(TProp.Voltage_UVCurve)] := PtrInt(@obj.UVCurve);
    PropertyOffset2[ord(TProp.Voltage_UVCurve)] := PtrInt(TCC_CurveClass);
    PropertyFlags[ord(TProp.Voltage_UVCurve)] := [TPropertyFlag.AllowNone];

    PropertyType[ord(TProp.DOC_PhaseCurveInner)] := TPropertyType.DSSObjectReferenceProperty;
    PropertyOffset[ord(TProp.DOC_PhaseCurveInner)] := PtrInt(@obj.DOC_PhaseCurveInner);
    PropertyOffset2[ord(TProp.DOC_PhaseCurveInner)] := PtrInt(TCC_CurveClass);
    PropertyFlags[ord(TProp.DOC_PhaseCurveInner)] := [TPropertyFlag.AllowNone];

    PropertyType[ord(TProp.MonitoredObj)] := TPropertyType.DSSObjectReferenceProperty;
    PropertyOffset[ord(TProp.MonitoredObj)] := PtrInt(@obj.MonitoredElement);
    PropertyOffset2[ord(TProp.MonitoredObj)] := 0;
    PropertyWriteFunction[ord(TProp.MonitoredObj)] := @SetObjMonitoredElement;
    PropertyFlags[ord(TProp.MonitoredObj)] := [TPropertyFlag.WriteByFunction, TPropertyFlag.Required];//[TPropertyFlag.CheckForVar]; // not required for general cktelements

    PropertyType[ord(TProp.SwitchedObj)] := TPropertyType.DSSObjectReferenceProperty;
    PropertyOffset[ord(TProp.SwitchedObj)] := PtrInt(@obj.controlledElement);
    PropertyOffset2[ord(TProp.SwitchedObj)] := 0;
    PropertyWriteFunction[ord(TProp.SwitchedObj)] := @SetObjControlledElement;
    PropertyFlags[ord(TProp.SwitchedObj)] := [TPropertyFlag.WriteByFunction];

    // boolean properties
    PropertyType[ord(TProp.EventLog)] := TPropertyType.BooleanProperty;
    PropertyType[ord(TProp.DebugTrace)] := TPropertyType.BooleanProperty;
    PropertyType[ord(TProp.DistReverse)] := TPropertyType.BooleanProperty;
    PropertyType[ord(TProp.DOC_P1Blocking)] := TPropertyType.BooleanProperty;
    PropertyType[ord(TProp.SinglePhTrip)] := TPropertyType.BooleanProperty;
    PropertyType[ord(TProp.SinglePhLockout)] := TPropertyType.BooleanProperty;
    PropertyType[ord(TProp.Lock)] := TPropertyType.BooleanProperty;

    PropertyOffset[ord(TProp.EventLog)] := PtrInt(@obj.ShowEventLog);
    PropertyOffset[ord(TProp.DebugTrace)] := PtrInt(@obj.DebugTrace);
    PropertyOffset[ord(TProp.DistReverse)] := PtrInt(@obj.Dist_Reverse);
    PropertyOffset[ord(TProp.DOC_P1Blocking)] := PtrInt(@obj.DOC_P1Blocking);
    PropertyOffset[ord(TProp.SinglePhTrip)] := PtrInt(@obj.SinglePhTrip);
    PropertyOffset[ord(TProp.SinglePhLockout)] := PtrInt(@obj.SinglePhLockout);
    PropertyOffset[ord(TProp.Lock)] := PtrInt(@obj.Locked);

    PropertyType[ord(TProp.Reset)] := TPropertyType.BooleanActionProperty;
    PropertyOffset[ord(TProp.Reset)] := PtrInt(@DoReset);


    // string properties (with lower case transformation)
    PropertyType[ord(TProp.Generic_Variable)] := TPropertyType.StringProperty;
    PropertyOffset[ord(TProp.Generic_Variable)] := PtrInt(@obj.MonitorVariable);

    // integer properties
    PropertyType[ord(TProp.SwitchedTerm)] := TPropertyType.IntegerProperty;
    PropertyOffset[ord(TProp.SwitchedTerm)] := PtrInt(@obj.ElementTerminal);
    PropertyFlags[ord(TProp.SwitchedTerm)] := [TPropertyFlag.NonNegative, TPropertyFlag.NonZero];
    
    PropertyType[ord(TProp.MonitoredTerm)] := TPropertyType.IntegerProperty;
    PropertyOffset[ord(TProp.MonitoredTerm)] := PtrInt(@obj.MonitoredElementTerminal);
    PropertyFlags[ord(TProp.MonitoredTerm)] := [TPropertyFlag.NonNegative, TPropertyFlag.NonZero];

    PropertyType[ord(TProp.Shots)] := TPropertyType.IntegerProperty;
    PropertyOffset[ord(TProp.Shots)] := PtrInt(@obj.NumReclose);
    PropertyFlags[ord(TProp.Shots)] := [TPropertyFlag.NonNegative, TPropertyFlag.NonZero, TPropertyFlag.ValueOffset];
    PropertyValueOffset[ord(TProp.Shots)] := -1;

    // double properties (default type)
    PropertyOffset[ord(TProp.PhPickup)] := PtrInt(@obj.PhPickup);
    PropertyOffset[ord(TProp.OC_GndPickup)] := PtrInt(@obj.GndPickup);
    PropertyOffset[ord(TProp.PhInst)] := PtrInt(@obj.PhInst);

    PropertyOffset[ord(TProp.OC_GndInst)] := PtrInt(@obj.GndInst);
    PropertyFlags[ord(TProp.OC_GndInst)] := [TPropertyFlag.Units_A];

    PropertyOffset[ord(TProp.ResetTime)] := PtrInt(@obj.ResetTime);
    PropertyFlags[ord(TProp.ResetTime)] := [TPropertyFlag.Units_s, TPropertyFlag.NonNegative];
    
    PropertyOffset[ord(TProp.kvbase)] := PtrInt(@obj.kVBase);
    PropertyOffset[ord(TProp.MechanicalDelay)] := PtrInt(@obj.MechanicalDelay);
    PropertyOffset[ord(TProp.__46pctPickup)] := PtrInt(@obj.PctPickup46);
    PropertyOffset[ord(TProp.__46isqt)] := PtrInt(@obj.Isqt46);
    PropertyOffset[ord(TProp.__46BaseAmps)] := PtrInt(@obj.BaseAmps46);

    PropertyOffset[ord(TProp.DefiniteTimeDelay)] := PtrInt(@obj.DefiniteTimeDelay);
    PropertyFlags[ord(TProp.DefiniteTimeDelay)] := [TPropertyFlag.DynamicDefault, TPropertyFlag.NonNegative, TPropertyFlag.Units_s];

    PropertyOffset[ord(TProp.__47pctPickup)] := PtrInt(@obj.PctPickup47);
    PropertyOffset[ord(TProp.Generic_OverTrip)] := PtrInt(@obj.Overtrip);
    PropertyOffset[ord(TProp.Generic_UnderTrip)] := PtrInt(@obj.Undertrip);
    PropertyOffset[ord(TProp.TDPh)] := PtrInt(@obj.TDPh);
    PropertyOffset[ord(TProp.OC_TDGnd)] := PtrInt(@obj.TDGnd);
    PropertyOffset[ord(TProp.Z1mag)] := PtrInt(@obj.Z1mag);
    PropertyOffset[ord(TProp.Z1ang)] := PtrInt(@obj.Z1ang);
    PropertyOffset[ord(TProp.Z0mag)] := PtrInt(@obj.Z0mag);
    PropertyOffset[ord(TProp.Z0ang)] := PtrInt(@obj.Z0ang);
    PropertyOffset[ord(TProp.Mphase)] := PtrInt(@obj.Mphase);
    PropertyOffset[ord(TProp.Mground)] := PtrInt(@obj.Mground);
    PropertyOffset[ord(TProp.DOC_TiltAngleLow)] := PtrInt(@obj.DOC_TiltAngleLow);
    PropertyOffset[ord(TProp.DOC_TiltAngleHigh)] := PtrInt(@obj.DOC_TiltAngleHigh);
    PropertyOffset[ord(TProp.DOC_TripSettingLow)] := PtrInt(@obj.DOC_TripSetLow);
    PropertyOffset[ord(TProp.DOC_TripSettingHigh)] := PtrInt(@obj.DOC_TripSetHigh);
    PropertyOffset[ord(TProp.DOC_TripSettingMag)] := PtrInt(@obj.DOC_TripSetMag);
    PropertyOffset[ord(TProp.DOC_DelayInner)] := PtrInt(@obj.DOC_DelayInner);
    PropertyOffset[ord(TProp.DOC_PhaseTripInner)] := PtrInt(@obj.DOC_PhaseTripInner);
    PropertyOffset[ord(TProp.DOC_TDPhaseInner)] := PtrInt(@obj.DOC_TDPhaseInner);

    PropertyOffset[ord(TProp.RatedCurrent)] := PtrInt(@obj.RatedCurrent);
    PropertyFlags[ord(TProp.RatedCurrent)] := [TPropertyFlag.Unused, TPropertyFlag.Units_A];

    PropertyOffset[ord(TProp.InterruptingRating)] := PtrInt(@obj.InterruptingRating);
    PropertyFlags[ord(TProp.InterruptingRating)] := [TPropertyFlag.Unused, TPropertyFlag.Units_A];

    // Deprecated aliases

    PropertyFlags[ord(TProp.Breakertime)] := [TPropertyFlag.Deprecated, TPropertyFlag.Alias];
    PropertyRedundantWith[ord(TProp.Breakertime)] := ord(TProp.MechanicalDelay);
    PropertyDeprecatedMessage[ord(TProp.Breakertime)] := 'Replaced by `MechanicalDelay`';

    PropertyFlags[ord(TProp.Delay)] := [TPropertyFlag.Deprecated, TPropertyFlag.Alias];
    PropertyRedundantWith[ord(TProp.Delay)] := ord(TProp.DefiniteTimeDelay);
    PropertyDeprecatedMessage[ord(TProp.Delay)] := 'Replaced by `DefiniteTimeDelay`';

    PropertyFlags[ord(TProp.GroundCurve)] := [TPropertyFlag.Deprecated, TPropertyFlag.Alias];
    PropertyRedundantWith[ord(TProp.GroundCurve)] := ord(TProp.OC_GndCurve);
    PropertyDeprecatedMessage[ord(TProp.GroundCurve)] := 'Replaced by `OC_GndCurve`';

    PropertyFlags[ord(TProp.GroundTrip)] := [TPropertyFlag.Deprecated, TPropertyFlag.Alias];
    PropertyRedundantWith[ord(TProp.GroundTrip)] := ord(TProp.OC_GndPickup);
    PropertyDeprecatedMessage[ord(TProp.GroundTrip)] := 'Replaced by `OC_GndPickup`';

    PropertyFlags[ord(TProp.GroundInst)] := [TPropertyFlag.Deprecated, TPropertyFlag.Alias];
    PropertyRedundantWith[ord(TProp.GroundInst)] := ord(TProp.OC_GndInst);
    PropertyDeprecatedMessage[ord(TProp.GroundInst)] := 'Replaced by `OC_GndInst`';

    PropertyFlags[ord(TProp.TDGround)] := [TPropertyFlag.Deprecated, TPropertyFlag.Alias];
    PropertyRedundantWith[ord(TProp.TDGround)] := ord(TProp.OC_TDGnd);
    PropertyDeprecatedMessage[ord(TProp.TDGround)] := 'Replaced by `OC_TDGnd`';

    PropertyFlags[ord(TProp.Phasecurve)] := [TPropertyFlag.Deprecated, TPropertyFlag.Alias];
    PropertyRedundantWith[ord(TProp.Phasecurve)] := ord(TProp.PhCurve);
    PropertyDeprecatedMessage[ord(TProp.Phasecurve)] := 'Replaced by `PhCurve`';

    PropertyFlags[ord(TProp.PhaseTrip)] := [TPropertyFlag.Deprecated, TPropertyFlag.Alias];
    PropertyRedundantWith[ord(TProp.PhaseTrip)] := ord(TProp.PhPickup);
    PropertyDeprecatedMessage[ord(TProp.PhaseTrip)] := 'Replaced by `PhPickup`';

    PropertyFlags[ord(TProp.PhaseInst)] := [TPropertyFlag.Deprecated, TPropertyFlag.Alias];
    PropertyRedundantWith[ord(TProp.PhaseInst)] := ord(TProp.PhInst);
    PropertyDeprecatedMessage[ord(TProp.PhaseInst)] := 'Replaced by `PhInst`';

    PropertyFlags[ord(TProp.TDPhase)] := [TPropertyFlag.Deprecated, TPropertyFlag.Alias];
    PropertyRedundantWith[ord(TProp.TDPhase)] := ord(TProp.TDPh);
    PropertyDeprecatedMessage[ord(TProp.TDPhase)] := 'Replaced by `TDPh`';

    PropertyFlags[ord(TProp.overtrip)] := [TPropertyFlag.Deprecated, TPropertyFlag.Alias];
    PropertyRedundantWith[ord(TProp.overtrip)] := ord(TProp.Generic_OverTrip);
    PropertyDeprecatedMessage[ord(TProp.overtrip)] := 'Replaced by `Generic_OverTrip`';

    PropertyFlags[ord(TProp.undertrip)] := [TPropertyFlag.Deprecated, TPropertyFlag.Alias];
    PropertyRedundantWith[ord(TProp.undertrip)] := ord(TProp.Generic_UnderTrip);
    PropertyDeprecatedMessage[ord(TProp.undertrip)] := 'Replaced by `Generic_UnderTrip`';

    PropertyFlags[ord(TProp.Variable)] := [TPropertyFlag.Deprecated, TPropertyFlag.Alias];
    PropertyRedundantWith[ord(TProp.Variable)] := ord(TProp.Generic_Variable);
    PropertyDeprecatedMessage[ord(TProp.Variable)] := 'Replaced by `Generic_Variable`';

    PropertyFlags[ord(TProp.Overvoltcurve)] := [TPropertyFlag.Deprecated, TPropertyFlag.Alias];
    PropertyRedundantWith[ord(TProp.Overvoltcurve)] := ord(TProp.Voltage_OVCurve);
    PropertyDeprecatedMessage[ord(TProp.Overvoltcurve)] := 'Replaced by `Voltage_OVCurve`';

    PropertyFlags[ord(TProp.Undervoltcurve)] := [TPropertyFlag.Deprecated, TPropertyFlag.Alias];
    PropertyRedundantWith[ord(TProp.Undervoltcurve)] := ord(TProp.Voltage_UVCurve);
    PropertyDeprecatedMessage[ord(TProp.Undervoltcurve)] := 'Replaced by `Voltage_UVCurve`';

    ActiveProperty := NumPropsThisClass;
    inherited DefineProperties();
end;

function TRelay.NewObject(const ObjName: String; Activate: Boolean): Pointer;
var
    obj: TObj;
begin
    obj := TObj.Create(Self, ObjName);
    if Activate then 
        ActiveCircuit.SetActiveCktElement(obj);
    obj.ClassIndex := AddObjectToList(obj, Activate);
    Result := obj;
end;

procedure TRelayObj.PropertySideEffects(Idx: Integer; previousIntVal: Integer; setterFlags: TDSSPropertySetterFlags);
var
    i: Integer;
begin
    case Idx of
        // Default the controlled element to the monitored element
        ord(TProp.MonitoredObj):
            SetControlledElement(MonitoredElement);
        ord(TProp.MonitoredTerm):
            ElementTerminal := MonitoredElementTerminal;
        // ord(TProp.RecloseIntervals): -- changed in r3326, zero allowed
        //     if NumReclose = 0 then
        //         NumReclose := 1;
        ord(TProp.Variable):
            MonitorVariable := DSSLowerCase(MonitorVariable);
        ord(TProp.typ):
        begin // Set Default Reclose Intervals
            // Set Definite Time Defaults
            case ControlType of
                TRelayType.Current:
                    DefiniteTimeDelay := 0.0;
                TRelayType.Voltage:
                    DefiniteTimeDelay := 0.0;
                TRelayType.RevPower:
                    DefiniteTimeDelay := 0.1;
                TRelayType.NegCurrent, 
                TRelayType.NegVoltage:
                    DefiniteTimeDelay := 0.1;
                TRelayType.Generic:
                    DefiniteTimeDelay := 0.1;
                TRelayType.Distance:
                    DefiniteTimeDelay := 0.1;
                TRelayType.TD21:
                    DefiniteTimeDelay := 0.1;
                TRelayType.DOC:
                    DefiniteTimeDelay := 0.0;
            else
                DefiniteTimeDelay := 0.0;
            end;

            case ControlType of
                TRelayType.Current:
                begin
                    RecloseIntervals[1] := 0.5;
                    RecloseIntervals[2] := 2.0;
                    RecloseIntervals[3] := 2.0;
                    NumReclose := 3;
                    SetAsNextSeq(Ord(TProp.Shots));
                    SetAsNextSeq(Ord(TProp.RecloseIntervals));
                end;
                TRelayType.Voltage:
                begin
                    RecloseIntervals[3] := 5.0;
                    NumReclose := 1;
                    SetAsNextSeq(Ord(TProp.Shots));
                    SetAsNextSeq(Ord(TProp.RecloseIntervals));
                end;
                TRelayType.DOC:
                begin
                    NumReclose := 0;
                    SetAsNextSeq(Ord(TProp.Shots));
                    SetAsNextSeq(Ord(TProp.RecloseIntervals));
                end;
            end;
        end;
        ord(TProp.Normal):
            NormalStateSet := TRUE;
        ord(TProp.action), ord(TProp.State):
            if not NormalStateSet then
            begin
                for i := 1 to stateNPhases do
                begin
                    NormalStates[i] := PresentStates[i];
                end;
                NormalStateSet := TRUE;
            end;
    end;
    inherited PropertySideEffects(Idx, previousIntVal, setterFlags);
end;

procedure TRelayObj.MakeLike(OtherPtr: Pointer);
var
    Other: TObj;
    i: Integer;
begin
    inherited MakeLike(OtherPtr);
    Other := TObj(OtherPtr);
    FNPhases := Other.Fnphases;
    SetNConds(Other.FNConds); // Force Reallocation of terminal stuff
    ShowEventLog := Other.ShowEventLog; // but leave DebugTrace off

    ElementTerminal := Other.ElementTerminal;
    SetControlledElement(Other.controlledElement);  // Pointer to target circuit element

    SetMonitoredElement(Other.MonitoredElement);  // Pointer to target circuit element
    MonitoredElementTerminal := Other.MonitoredElementTerminal;  // Pointer to target circuit element

    PhCurve := Other.PhCurve;
    GndCurve := Other.GndCurve;
    OVCurve := Other.OVCurve;
    UVcurve := Other.UVcurve;
    PhPickup := Other.PhPickup;
    GndPickup := Other.GndPickup;
    TDPh := Other.TDPh;
    TDGnd := Other.TDGnd;
    PhInst := Other.PhInst;
    GndInst := Other.GndInst;
    ResetTime := Other.Resettime;
    NumReclose := Other.NumReclose;
    DefiniteTimeDelay := Other.DefiniteTimeDelay;
    MechanicalDelay := Other.MechanicalDelay;
    SinglePhTrip := Other.SinglePhTrip;
    SinglePhLockout := Other.SinglePhLockout;
    InterruptingRating := Other.InterruptingRating;

    // Already allocated
    for i := 1 to NumReclose do
        RecloseIntervals[i] := Other.RecloseIntervals[i];

    kVBase := Other.kVBase;
    Locked := Other.Locked;

    phaseState[0].Init();
    for i := 1 to High(phaseState) do
    begin
        phaseState[i].Init();
    end;

    NormalStateSet := Other.NormalStateSet;

    ControlType := Other.ControlType;
    CondOffset := Other.CondOffset;

    // 46 Relay  Neg Seq Current
    PickupAmps46 := Other.PickupAmps46;
    PctPickup46 := Other.PctPickup46;
    BaseAmps46 := Other.BaseAmps46;
    Isqt46 := Other.Isqt46;

    // 47 Relay
    PickupVolts47 := Other.PickupVolts47;
    PctPickup47 := Other.PctPickup47;

    // Generic Relay
    MonitorVariable := Other.MonitorVariable;
    OverTrip := Other.OverTrip;
    UnderTrip := Other.UnderTrip;

    // Distance Relays
    Z1Mag := Other.Z1Mag;
    Z1Ang := Other.Z1Ang;
    Z0Mag := Other.Z0Mag;
    Z0Ang := Other.Z0Ang;
    Mphase := Other.Mphase;
    Mground := Other.Mground;
    Dist_Reverse := Other.Dist_Reverse;

    // Directional Overcurrent Relay
    DOC_TiltAngleLow := Other.DOC_TiltAngleLow;
    DOC_TiltAngleHigh := Other.DOC_TiltAngleHigh;
    DOC_TripSetLow := Other.DOC_TripSetLow;
    DOC_TripSetHigh := Other.DOC_TripSetHigh;
    DOC_TripSetMag := Other.DOC_TripSetMag;
    DOC_DelayInner := Other.DOC_DelayInner;
    DOC_PhaseCurveInner := Other.DOC_PhaseCurveInner;
    DOC_TDPhaseInner := Other.DOC_TDPhaseInner;
    DOC_PhaseTripInner := Other.DOC_PhaseTripInner;
    DOC_P1Blocking := Other.DOC_P1Blocking;
end;

constructor TRelayObj.Create(ParClass: TDSSClass; const RelayName: String);
var
    i: Integer;
begin
    inherited Create(ParClass, RelayName);
    DSSObjType := ParClass.DSSClassType;

    DebugTrace := FALSE;

    SetControlledElement(NIL);
    PreviousControlledElement := NIL;
    ElementTerminal := 1;

    MonitoredElementTerminal := 1;
    SetMonitoredElement(NIL);

    ControlType := TRelayType.Current;
    PhCurve := NIL;
    GndCurve := NIL;
    OVCurve := NIL;
    UVcurve := NIL;
    PhPickup := 1.0;
    GndPickup := 1.0;
    TDPh := 1.0;
    TDGnd := 1.0;
    PhInst := 0.0;
    GndInst := 0.0;
    ResetTime := 15.0;
    NumReclose := 3;
    RatedCurrent := 0.0;
    InterruptingRating := 0.0;

    RecloseIntervals := NIL;
    Reallocmem(RecloseIntervals, SizeOf(Double) * 4); // fixed allocation of 4
    RecloseIntervals[1] := 0.5;
    RecloseIntervals[2] := 2.0;
    RecloseIntervals[3] := 2.0;

    Isqt46 := 1.0;
    BaseAmps46 := 100.0;
    PctPickup46 := 20.0;
    PickupAmps46 := BaseAmps46 * PctPickup46 * 0.01;

    PctPickup47 := 2.0;

    overtrip := 1.2;
    undertrip := 0.8;

    Z1Mag := 0.7;
    Z1Ang := 64.0;
    Z0Mag := 2.1;
    Z0Ang := 68.0;
    Mphase := 0.7;
    Mground := 0.7;
    td21_i := -1;
    td21_h := NIL;
    td21_dV := NIL;
    td21_Uref := NIL;
    td21_dI := NIL;
    td21_pt := 0;
    td21_stride := 0;
    td21_quiet := 0;
    Dist_Reverse := FALSE;

    DOC_TiltAngleLow := 90.0;
    DOC_TiltAngleHigh := 90.0;
    DOC_TripSetLow := 0;
    DOC_TripSetHigh := -1.0;
    DOC_TripSetMag := -1.0;

    DOC_DelayInner := -1.0;
    DOC_PhaseCurveInner := NIL;
    DOC_PhaseTripInner := 1.0;
    DOC_TDPhaseInner := 1.0;
    DOC_P1Blocking := TRUE;

    // PresentStates/NormalStates/NormalStateSet/stateNPhases
    // are already initialized on parent class
    SetLength(phaseState, stateNPhases + 1);
    for i := 0 to stateNPhases do
    begin
        phaseState[i].Init();
    end;
    // GroundTarget := FALSE;

    Locked := false;

    NextTripTime := -1.0;  // not set to trip

    cBuffer := NIL; // Complex buffer
    cvBuffer := NIL;

    DSSObjType := ParClass.DSSClassType;
end;

destructor TRelayObj.Destroy;
begin
    ReallocMem(RecloseIntervals, 0);
    if Assigned(cBuffer) then
        ReallocMem(cBuffer, 0);
    if Assigned (cvBuffer) then
        ReallocMem(cvBuffer, 0);
    if Assigned (td21_h) then
        ReallocMem (td21_h, 0);
    if Assigned (td21_dV) then
        ReallocMem (td21_dV, 0);
    if Assigned (td21_Uref) then
        ReallocMem (td21_Uref, 0);
    if Assigned (td21_dI) then
        ReallocMem (td21_dI, 0);

    inherited Destroy;
end;

procedure TRelayObj.RecalcElementData();
var
    i: Integer;
    prevNPhases: Integer;
    st: PPhaseState;
    clearPrev: Boolean;
begin
    if MonitoredElement <> NIL then
    begin
        FNphases := MonitoredElement.NPhases;       // Force number of phases to be same
        if MonitoredElementTerminal > MonitoredElement.NTerms() then
        begin
            DoErrorMsg(Format(_('Relay: "%s"'), [Name]),
                Format(_('Terminal no. "%d" does not exist.'), [MonitoredElementTerminal]),
                _('Re-specify terminal no.'), 384);
            Exit;
        end;

        // Sets name of i-th terminal's connected bus in Relay's buslist
        Setbus(1, MonitoredElement.GetBus(MonitoredElementTerminal));
        ReAllocMem(cBuffer, SizeOf(Complex) * MonitoredElement.Yorder);

        if (ControlType = TRelayType.Distance) or (ControlType = TRelayType.TD21) or (ControlType = TRelayType.DOC) then
            ReAllocMem(cvBuffer, SizeOf(Complex) * MonitoredElement.Yorder);

        CondOffset := (MonitoredElementTerminal - 1) * MonitoredElement.NConds(); // for speedy sampling

        if ControlType = TRelayType.Generic then
        begin
            if (MonitoredElement.DSSObjType and BASECLASSMASK) <> PC_ELEMENT then
            begin
                DoSimpleMsg('Relay %s: Monitored element for Generic relay is not a PC Element.', [Name], 385);
                Exit;
            end;

            MonitorVarIndex := (MonitoredElement as TPCElement).LookupVariable(MonitorVariable);
            if MonitorVarIndex < 1 then
            begin
                DoSimpleMsg('Relay "%s": Monitor variable "%s" does not exist.', [Name, MonitorVariable], 386);
                Exit;
            end;
        end;
    end;

    // Check for existence of Controlled Element

    // If previously assigned, reset HasOCPDevice flag in case this is a move
    clearPrev := false;
    if (PreviousControlledElement <> controlledElement) and (PreviousControlledElement <> NIL) then
    begin
        Exclude(PreviousControlledElement.Flags, Flg.HasOCPDevice);
        Exclude(PreviousControlledElement.Flags, Flg.HasAutoOCPDevice);
        clearPrev := true;
    end;

    if (controlledElement <> NIL) and (controlledElement <> PreviousControlledElement) then
    begin  // Both CktElement and monitored element must already exist
        clearPrev := false;
        controlledElement.SetActiveTerminalIdx(ElementTerminal);  // Make the 1 st terminal active

        // If the relay becomes disabled, leave at False
        if FEnabled then
        begin
            Include(controlledElement.Flags, Flg.HasOCPDevice);  // For Reliability calcs
            Include(controlledElement.Flags, Flg.HasAutoOCPDevice);  // For Reliability calcs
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
        for i := 1 to High(phaseState) do
        begin
            st := @phaseState[i];
            if PresentStates[i] = CTRL_CLOSE then
            begin
                controlledElement.SetConductorClosed(i, TRUE);
                st.LockedOut := FALSE;
                st.OperationCount := 1;
                st.ArmedForOpen := FALSE;
                continue;
            end;
            // CTRL_OPEN
            controlledElement.SetConductorClosed(i, FALSE);
            st.LockedOut := TRUE;
            st.OperationCount := NumReclose + 1;
            st.ArmedForClose := FALSE;
        end;

        PreviousControlledElement := controlledElement;
    end;

    if clearPrev then
    begin
        PreviousControlledElement := NIL;
    end;

    if (controlledElement = NIL) then
    begin
        // element not found/set
        DoErrorMsg(Format(_('Relay: "%s"'), [Self.Name]), 
            _('CktElement for SwitchedObj is not set.'),
            _('Element must be defined previously.'), 387);
    end;

    // Misc stuff

    PickupAmps46 := BaseAmps46 * PctPickup46 * 0.01;

    if FNPhases = 1 then
        vbase := kVBase * 1000.0
    else
        vbase := kVBase / SQRT3 * 1000.0;

    PickupVolts47 := vbase * PctPickup47 * 0.01;

    if (ControlType = TRelayType.Distance) or (ControlType = TRelayType.TD21) then
    begin
        Dist_Z1 := pclx(Z1Mag, Z1Ang / RadiansToDegrees);
        Dist_Z0 := pclx(Z0Mag, Z0Ang / RadiansToDegrees);
        Dist_K0 := ((Dist_Z0 - Dist_Z1) / 3.0) / Dist_Z1;
    end;
end;

procedure TRelayObj.MakePosSequence();
begin
    if MonitoredElement <> NIL then
    begin
        FNphases := MonitoredElement.NPhases;
        SetNConds(FNphases);
        Setbus(1, MonitoredElement.GetBus(ElementTerminal));

        // Allocate a buffer big enough to hold everything from the monitored element
        ReAllocMem(cBuffer, SizeOf(cbuffer[1]) * MonitoredElement.Yorder);

        if (ControlType = TRelayType.Distance) or (ControlType = TRelayType.TD21) or (ControlType = TRelayType.DOC) then
            ReAllocMem(cvBuffer, SizeOf(cvBuffer[1]) * MonitoredElement.Yorder);

        CondOffset := (ElementTerminal - 1) * MonitoredElement.NConds(); // for speedy sampling
    end;

    if FNPhases = 1 then
        vbase := kVBase * 1000.0
    else
        vbase := kVBase / SQRT3 * 1000.0;

    PickupVolts47 := vbase * PctPickup47 * 0.01;
    inherited;
end;

procedure TRelayObj.DoPendingAction(const Code, ProxyHdl: Integer);
var
    i, PhIdx: Integer;
    ph_debug: String;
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

    if DebugTrace then
    begin
        if SinglePhTrip then
            ph_debug := IntToStr(PhIdx)
        else
            ph_debug := 'ALL';

        AppendToEventLog(FullName(),
            Format('Debug DoPendingAction Code=%d Phase=%s State=%s ArmedOpen=%s ArmedForClose=%s ArmedForReset=%s Count=%d NumReclose=%d',
            [Integer(Code), ph_debug, PropertyValue(ord(TProp.State)), BoolToStr(st.ArmedForOpen, true), BoolToStr(st.ArmedForClose, true), BoolToStr(st.ArmedForReset, true), st.OperationCount, NumReclose])
        );
    end;

    controlledElement.SetActiveTerminalIdx(ElementTerminal); // Set active terminal of CktElement to terminal 1

    case Code of
        Integer(CTRL_OPEN):
        begin
            if SinglePhTrip then
            begin
                if PresentStates[PhIdx] <> CTRL_CLOSE then
                    Exit; // Nothing to do

                if not st.ArmedForOpen then
                begin
                    // ignore if we became disarmed in meantime
                    Exit;
                end;

                ControlledElement.SetConductorClosed(PhIdx, false);   // Open phase of active terminal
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
                            // Check LockedOut to skip individual phase that were previously locked out
                            if (i = PhIdx) or (phaseState[i].LockedOut) then
                                continue;
                                
                            controlledElement.SetConductorClosed(i, false);
                            PresentStates[i] := CTRL_OPEN;
                            phaseState[i].LockedOut := true;
                            phaseState[i].ArmedForOpen := false;
                            if ShowEventLog then
                                AppendtoEventLog(FullName(), Format('Phase %d opened (1ph trip) & locked out (3ph lockout)', [i]));
                        end;
                    end;
                end
                else
                begin
                    if ShowEventLog then
                        AppendtoEventLog(FullName(), Format('Phase %d opened on %s (1ph trip)', [PhIdx, st.Target]));
                end;
                st.ArmedForOpen := false;

                Exit;
            end;
            
            // 3-Ph Trip

            // Analyze each phase separately even if using 3-phase trip as states may not be the same.
            for i := 1 to stateNPhases do
            begin
                if PresentStates[i] <> CTRL_CLOSE then
                    continue; // Nothing to do for this phase

                if st.ArmedForOpen then
                begin   // ignore if we became disarmed in meantime

                    ControlledElement.SetConductorClosed(i, false);   // Open phases of active terminal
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
            end;
            st.ArmedForOpen := false; // Report target only once for 3ph trip.
            if ControlType = TRelayType.TD21 then
                td21_quiet := td21_pt + 1;

            Exit;
        end;
        Integer(CTRL_CLOSE):
        begin
            if SinglePhTrip then
            begin
                if PresentStates[PhIdx] <> CTRL_OPEN then
                    Exit; // Nothing to do

                if st.ArmedForClose and not st.LockedOut then
                begin
                    ControlledElement.SetConductorClosed(PhIdx, true);    // Close phase of active terminal
                    PresentStates[PhIdx] := CTRL_CLOSE;
                    if ShowEventLog then
                        AppendtoEventLog(FullName(), Format('Phase %d closed (1ph reclosing)', [PhIdx]));

                    // Count reclosing operations for each phase on single ph trip
                    Inc(st.OperationCount);
                    st.ArmedForClose := false;
                end;

                Exit;
            end;
            
            // 3-Ph Trip
            for i := 1 to stateNPhases do
            begin
                if PresentStates[i] <> CTRL_OPEN then
                    continue; // Nothing to do for this phase

                // Check LockedOut to skip individual phases that were previously locked out
                if st.ArmedForClose and not phaseState[i].LockedOut and not st.LockedOut then
                begin
                    ControlledElement.SetConductorClosed(i, true); // Close phases of active terminal
                    PresentStates[i] := CTRL_CLOSE;
                    if ShowEventLog then
                        AppendtoEventLog(FullName(), Format('Phase %d closed (3ph reclosing)', [i]));
                end;
            end;

            st.ArmedForClose := false;
            Inc(st.OperationCount);
            if ControlType = TRelayType.TD21 then
                td21_quiet := td21_pt div 2;

            Exit;
        end;
        Integer(CTRL_RESET):
        begin
            if SinglePhTrip then
            begin
                if PresentStates[phIdx] <> CTRL_CLOSE then
                    Exit; // Nothing to do

                if not st.ArmedForOpen then // Don't reset if we just rearmed
                begin
                    st.OperationCount := 1;
                    if ShowEventLog then
                        AppendtoEventLog(FullName(), Format('Phase %d reset (1ph reset)', [PhIdx]));
                end;

                Exit;
            end;

            // 3-Phase Trip
            for i := 1 to stateNPhases do
            begin
                if PresentStates[i] <> CTRL_CLOSE then
                    continue; // Nothing to do for this phase

                if not st.ArmedForOpen then // Don't reset if we just rearmed
                begin
                    st.OperationCount := 1; 
                    if ShowEventLog then
                        AppendtoEventLog(FullName(), 'Phase ALL reset (3ph reset)');
                end;
                Break; // no need to loop at all closed phases
            end;
            if st.ArmedForReset and not st.LockedOut then
            begin
                if ControlType = TRelayType.TD21 then
                    td21_quiet := td21_pt div 2
            end;
            Exit;
        end;
    end;
end;

procedure TRelayObj.Sample();
begin
    SyncState(true);

    if DebugTrace then
        AppendtoEventLog('Debug Sample: ' + FullName(), Format('FPresentState: %s ', [PropertyValue(ord(TProp.State))]));

    case ControlType of
        TRelayType.Current:
            OverCurrentLogic(); // Current
        TRelayType.Voltage:
            VoltageLogic(); // Reclosing Voltage Relay - definite time
        TRelayType.RevPower:
            RevPowerLogic(); // one shot to lockout
        TRelayType.NegCurrent:
            NegSeq46Logic(); // one shot to lockout
        TRelayType.NegVoltage:
            NegSeq47Logic(); // one shot to lockout
        TRelayType.Generic:
            GenericLogic(); // one shot to lockout
        TRelayType.Distance:
            DistanceLogic();
        TRelayType.TD21:
            TD21Logic();
        TRelayType.DOC:
            DirectionalOvercurrentLogic();
    end;
end;

procedure TRelayObj.Reset();
var
    i: Integer;
    st: PPhaseState;
begin
    if Locked or (ControlledElement = NIL) then
        Exit;

    if ShowEventLog then
        AppendToEventLog (Self.FullName(), _('Resetting'));

    NextTripTime := -1.0;  // not set to trip
    controlledElement.SetActiveTerminalIdx(ElementTerminal); //NOTE: this is missing on EPRI's

    // GroundTarget := FALSE;

    for i := 1 to High(phaseState) do
    begin
        st := @phaseState[i];
        PresentStates[i] := NormalStates[i];

        st.ArmedForOpen := false;
        st.ArmedForClose := false;
        st.ArmedForReset := false;
        st.PhaseTarget := false;

        if NormalStates[i] = CTRL_OPEN then
        begin
            controlledElement.SetConductorClosed(i, FALSE);
            st.LockedOut := TRUE;
            st.OperationCount := NumReclose + 1;
            continue;
        end;
        // NormalStates[i] = CTRL_CLOSE
        controlledElement.SetConductorClosed(i, TRUE);
        st.LockedOut := FALSE;
        st.OperationCount := 1;
    end;
end;

procedure TRelayObj.SetPresentState(ph: Integer; Value: EControlAction);
var
    st: PPhaseState;
begin
    if (ph <= 0) or (ph > High(phaseState)) then
        Exit;

    if PresentStates[ph] = Value then
        Exit;

    PresentStates[ph] := Value;

    if controlledElement = nil then
        Exit;

    controlledElement.SetActiveTerminalIdx(ElementTerminal);
    
    st := @phaseState[ph];
    if Value = CTRL_OPEN then
    begin
        controlledElement.SetConductorClosed(ph, false);
        st.LockedOut := true;
        st.OperationCount := NumReclose + 1;
        st.ArmedForClose := false;
        st.ArmedForReset := false;
        Exit;
    end;

    // Value = CTRL_CLOSE
    controlledElement.SetConductorClosed(ph, true);
    st.LockedOut := false;
    st.OperationCount := 1;
    st.ArmedForOpen := false;
    st.ArmedForReset := false;
end;

procedure TRelayObj.GenericLogic();
// Generic relays only work on PC Elements With control terminals
var
    VarValue: Double;
    st: PPhaseState;
begin
    // Per-phase trip and lockout don't apply. 3-Phase trip only.
    st := @phaseState[0];
    VarValue := TPCElement(MonitoredElement).GetVariable(MonitorVarIndex);

    // Check for Trip
    if (VarValue > OverTrip) or (VarValue < UnderTrip) then
    begin
        if not st.ArmedForOpen then  // push the trip operation and arm to trip
        begin
            st.Target := TPCElement(MonitoredElement).VariableName(MonitorVarIndex);
            LastEventHandle := ActiveCircuit.ControlQueue.Push(DefiniteTimeDelay + MechanicalDelay, CTRL_OPEN, 0, Self);
            st.OperationCount := NumReclose + 1;  // force a lockout
            st.ArmedForOpen := TRUE;
        end
    end
    else // Within bounds
    begin // Less Than pickup value: reset if armed
        if st.ArmedForOpen then    // We became unarmed, so reset and disarm
        begin
            LastEventHandle := ActiveCircuit.ControlQueue.Push(ResetTime, CTRL_RESET, 0, Self);
            st.ArmedForOpen := FALSE;
        end;
    end;
end;

procedure TRelayObj.NegSeq46Logic();
// Negative Sequence Current Relay
// Patterned after Basler relay
var
    NegSeqCurrentMag, TripTime: Double;
    iOffset: Integer;
    I012: array[1..3] of Complex;
    st: PPhaseState;
begin
    // Per-phase trip and lockout don't apply. 3-Phase trip only.
    st := @phaseState[0];

    MonitoredElement.GetCurrents(cBuffer);
    iOffset := (MonitoredElementTerminal - 1) * MonitoredElement.NConds();  // offset for active terminal
    Phase2SymComp(pComplexArray(@cBuffer[iOffset + 1]), pComplexArray(@I012));
    NegSeqCurrentMag := Cabs(I012[3]);
    if NegSeqCurrentMag >= PickupAmps46 then
    begin
        if not st.ArmedForOpen then  // push the trip operation and arm to trip
        begin
            st.Target := '-Seq Curr';
            // simple estimate of trip time assuming current will be constant
            if DefiniteTimeDelay > 0.0 then
                Triptime := DefiniteTimeDelay
            else
                Triptime := Isqt46 / sqr(NegSeqCurrentMag / BaseAmps46); // Sec
            LastEventHandle := ActiveCircuit.ControlQueue.Push(TripTime + MechanicalDelay, CTRL_OPEN, 0, Self);
            st.OperationCount := NumReclose + 1;  // force a lockout
            st.ArmedForOpen := TRUE;
        end
    end
    else
    begin // Less Than pickup value: reset if armed
        if st.ArmedForOpen then    // We became unarmed, so reset and disarm
        begin
            LastEventHandle := ActiveCircuit.ControlQueue.Push(ResetTime, CTRL_RESET, 0, Self);
            st.ArmedForOpen := FALSE;
        end;
    end;
end;

procedure TRelayObj.OvercurrentLogic();
var
    i: Integer;
    cmag: Double;
    csum: Complex;
    MaxOperatingCount: Integer;

    GroundTime,
    PhaseTime,
    TripTime,
    TimeTest: Double;

    st: PPhaseState;
begin
    // Check largest Current of all phases of monitored element
    MonitoredElement.GetCurrents(cBuffer);

    for i := High(phaseState) downto 1 do
    begin
        if PresentStates[i] = CTRL_CLOSE then
            Break; // Continue sampling if at least one phase is closed.
        if i = 1 then
            Exit;  // Exit sampling if none of the phases is closed.
    end;

     // Identify number of operations.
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

    GroundTime := -1.0;

    // Check Ground Trip, if any
    if ((GndCurve <> nil) or (DefiniteTimeDelay > 0.0)) and (GndPickup > 0.0) then
    begin
        csum := 0;
        for i := (1 + CondOffset) to (Fnphases + CondOffset) do
            csum += cBuffer[i];

        cmag := Cabs(csum);
        if (GndInst > 0.0) and (cmag >= GndInst) and (MaxOperatingCount = 1) then
        begin
            GroundTime := 0.01;      // Inst trip on first operation
            if DebugTrace then
                AppendToEventLog('Debug Sample: Relay.' + Self.Name, Format('Gnd Instantaneous Trip: Mag=%.3g, Time=%.3g', [cmag, GroundTime]));
        end
        else
        begin
            if (DefiniteTimeDelay > 0.0) then
            begin  // Definite Time Ground Relay
                if (cmag >= GndPickup) then
                begin
                    GroundTime := DefiniteTimeDelay;
                    if DebugTrace then
                        AppendToEventLog('Debug Sample: Relay.' + Self.Name, Format('Gnd Definite Time Trip: Mag=%.3g, Time=%.3g', [cmag, GroundTime]));
                end;
            end
            else
            begin
                GroundTime := TDGnd * GndCurve.GetTCCTime(cmag / GndPickup);
                if (GroundTime > 0.0) and DebugTrace then
                    AppendToEventLog('Debug Sample: Relay.' + Self.Name, Format('Gnd Curve Trip: Mag=%.3g, Time=%.3g', [cmag / GndPickup, GroundTime]));
            end;
        end;
    end;

    if GroundTime > 0.0 then
    begin
        // If GroundTime > 0 then we have a ground trip
        // GroundTarget := true;
    end;

    if SinglePhTrip then
    begin
        for i := 1 to stateNPhases do
        begin
            if PresentStates[i] <> CTRL_CLOSE then
                continue;
            if Groundtime > 0.0 then
                TripTime := GroundTime
            else
                TripTime := -1.0;  // initialize trip time for this phase.

            PhaseTime := -1.0;  // No trip

            st := @phaseState[i];

            // Check Phase Trip, if any -- Check current at i phase of monitored element
            if ((PhCurve <> nil) or (DefiniteTimeDelay > 0.0)) and (PhPickup > 0.0) then
            begin
                cmag := Cabs(cBuffer[i + CondOffset]);

                if (PhInst > 0.0) and (cmag >= PhInst) and (phaseState[i].OperationCount = 1) then
                begin
                    PhaseTime := 0.01;  // Inst trip on first operation

                    if DebugTrace then
                        AppendToEventLog('Debug Sample: Relay.' + Self.Name, Format('Ph Instantaneous (1-Phase) Trip: Phase=%d, Mag=%.3g, Time=%.3g', [i, cmag, PhaseTime]));
                end
                else
                begin
                    if DefiniteTimeDelay > 0.0 then
                    begin  // Definite Time Phase Relay
                        if (cmag >= PhPickup) then
                        begin
                            TimeTest := DefiniteTimeDelay;

                            if DebugTrace then
                                AppendToEventLog('Debug Sample: Relay.' + Self.Name, Format('Ph Definite Time (1-Phase) Trip: Phase=%d, Mag=%.3g, Time=%.3g', [i, cmag, TimeTest]));
                        end
                        else
                            TimeTest := -1.0;
                    end
                    else
                    begin
                        TimeTest := TDPh * PhCurve.GetTCCTime(cmag / PhPickup);

                        if (TimeTest > 0.0) and DebugTrace then
                            AppendToEventLog('Debug Sample: Relay.' + Self.Name, Format('Ph Curve (1-Phase) Trip: Phase=%d, Mag=%.3g, Time=%.3g', [i, cmag / PhPickup, TimeTest]));
                    end;
                    if (TimeTest > 0.0) then
                        PhaseTime := TimeTest;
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
                    with ActiveCircuit do   // Then arm for an open operation
                    begin

                        st.Target := '';

                        if TripTime = GroundTime then
                        begin
                            if Abs(Groundtime - 0.01) < EPSILON then
                                st.Target := 'Gnd Instantaneous'
                            else
                            if Groundtime = DefiniteTimeDelay then
                                st.Target := 'Gnd Definite Time'
                            else
                                st.Target := 'Gnd Curve';
                        end;
                        if TripTime = PhaseTime then
                        begin
                            if st.Target <> '' then
                                st.Target += ' + ';

                            if Abs(PhaseTime - 0.01) < EPSILON then
                                st.Target += 'Ph Instantaneous'
                            else
                            if PhaseTime = DefiniteTimeDelay then
                                st.Target += 'Ph Definite Time'
                            else
                                st.Target += 'Ph Curve';

                        end;

                        LastEventHandle := ActiveCircuit.ControlQueue.Push(TripTime + MechanicalDelay, CTRL_OPEN, i, Self);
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
                    LastEventHandle := ActiveCircuit.ControlQueue.Push(ResetTime, CTRL_RESET, i, Self);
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

    if Groundtime > 0.0 then
        TripTime := GroundTime
    else
        TripTime := -1.0;  // initialize trip time

    PhaseTime := -1.0;

    // Check Phase Trip, if any
    if ((PhCurve <> nil) or (DefiniteTimeDelay > 0.0)) and (PhPickup > 0.0) then
    begin
        for i := (1 + CondOffset) to (Fnphases + CondOffset) do
        begin
            cmag := Cabs(cBuffer[i]);
            if (PhInst > 0.0) and (cmag >= PhInst) and (st.OperationCount = 1) then
            begin
                PhaseTime := 0.01;  // Inst trip on first operation
                if DebugTrace then
                    AppendToEventLog('Debug Sample: Relay.' + Self.Name, Format('Ph Instantaneous (3-Phase) Trip: Phase=%d, Mag=%.3g, Time=%.3g', [i - CondOffset, cmag, PhaseTime]));

                Break; // FOR - if Inst, no sense checking other phases
            end
            else
            begin
                if DefiniteTimeDelay > 0.0 then
                begin // Definite Time Phase Relay
                    if (cmag >= PhPickup) then
                    begin
                        PhaseTime := DefiniteTimeDelay;
                        if DebugTrace then
                            AppendToEventLog('Debug Sample: Relay.' + Self.Name, Format('Ph Definite Time (3-Phase) Trip: Phase=%d, Mag=%.3g, Time=%.3g', [i - CondOffset, cmag, PhaseTime]));

                        Break; // FOR - if Definite Time, no sense checking other phases
                    end;
                end
                else
                begin
                    TimeTest := TDPh * PhCurve.GetTCCTime(cmag / PhPickup);

                    if (TimeTest > 0.0) and DebugTrace then
                        AppendToEventLog('Debug Sample: Relay.' + Self.Name, Format('Ph Curve (3-Phase) Trip: Phase=%d, Mag=%.3g, Time=%.3g', [i - CondOffset, cmag / PhPickup, TimeTest]));

                    if (TimeTest > 0.0) then
                    begin
                        if Phasetime < 0.0 then
                            PhaseTime := TimeTest
                        else
                            PhaseTime := Min(PhaseTime, TimeTest);
                    end;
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
            with ActiveCircuit do   // Then arm for an open operation
            begin
                st.Target := '';
                if TripTime = Groundtime then
                begin
                    if Abs(Groundtime - 0.01) < EPSILON then
                        st.Target := 'Gnd Instantaneous'
                    else
                    if Groundtime = DefiniteTimeDelay then
                        st.Target := 'Gnd Definite Time'
                    else
                        st.Target := 'Gnd Curve';
                end;
                if TripTime = Phasetime then
                begin
                    if st.Target <> '' then
                        st.Target += ' + ';

                    if Abs(PhaseTime - 0.01) < EPSILON then
                        st.Target += 'Ph Instantaneous'
                    else
                    if PhaseTime = DefiniteTimeDelay then
                        st.Target += 'Ph Definite Time'
                    else
                        st.Target += 'Ph Curve';
                end;

                LastEventHandle := ActiveCircuit.ControlQueue.Push(TripTime + MechanicalDelay, CTRL_OPEN, 0, Self);
                if MaxOperatingCount <= NumReclose then
                    ActiveCircuit.ControlQueue.Push(TripTime + MechanicalDelay + RecloseIntervals[MaxOperatingCount], CTRL_CLOSE, 0, Self);
                st.ArmedForOpen := true;
                st.ArmedForClose := true;
            end;
    end
    else
    begin
        if st.ArmedForOpen then
        begin
            // If current dropped below pickup, disarm trip and set for reset
            LastEventHandle := ActiveCircuit.ControlQueue.Push(ResetTime, CTRL_RESET, 0, Self);
            st.ArmedForOpen := false;
            st.ArmedForClose := false;
            st.PhaseTarget := false;
            // GroundTarget := false;
        end;
    end;
end;

procedure TRelayObj.DistanceLogic();
var
    i, j: Integer;
    Vloop, Iloop, Zloop, Ires, kIres, Zreach: Complex;
    i2, min_distance, fault_distance: Double;
    Targets: TStringList = NIL;
    PickedUp: Boolean;

    st: PPhaseState;
begin
    st := @phaseState[0];
    If st.LockedOut Then
        Exit;

    PickedUp := False;
    min_distance := 1.0e30;
    MonitoredElement.GetCurrents(cBuffer);

    if Dist_Reverse then
        for i := 1 to MonitoredElement.NPhases do
            cBuffer[i + CondOffset] := -cBuffer[i + CondOffset];

    Ires := 0;
    for i := 1 to MonitoredElement.Nphases do
        Ires += cBuffer[i + CondOffset];

    kIres := Dist_K0 * Ires;
    MonitoredElement.GetTermVoltages(MonitoredElementTerminal, cvBuffer);

    for i := 1 to MonitoredElement.NPhases do
    begin
        for j := i to MonitoredElement.NPhases do
        begin
            if (i = j) then
            begin
                Vloop := cvBuffer[i];
                Iloop := cBuffer[i + CondOffset] + kIres;
                Zreach := Dist_Z1 * Mground; // not Dist_Z0 because it's included in Dist_K0
            end
            else
            begin
                Vloop := cvBuffer[i] - cvBuffer[j];
                Iloop := cBuffer[i + CondOffset] - cBuffer[j + CondOffset];
                Zreach := Dist_Z1 * Mphase;
            end;

            i2 := Iloop.re * Iloop.re + Iloop.im * Iloop.im;
            if i2 > 0.1 then
            begin
                Zloop := Vloop / Iloop;

                // start with a very simple rectangular characteristic
                if DebugTrace and (ActiveCircuit.Solution.DynaVars.t > 0.043) then
                    AppendToEventLog(self.FullName(), Format('Zloop[%d,%d]=%.4f+j%.4f', [i, j, Zloop.re, Zloop.im]));

                if (Zloop.re >= 0) and (Zloop.im >= MIN_DISTANCE_REACTANCE) and (Zloop.re <= Zreach.re) and (Zloop.im <= Zreach.im) then
                begin
                    if not PickedUp then
                    begin
                        Targets := TStringList.Create();
                        Targets.Sorted := True;
                    end;
                    if (i = j) then
                    begin
                        Targets.Add(Format('G%d', [i]));
                    end
                    else
                    begin
                        Targets.Add(Format('P%d%d', [i, j]));
                    end;

                    fault_distance := cabs2(zloop) / cabs2 (zreach);
                    if fault_distance < min_distance then
                        min_distance := fault_distance;

                    PickedUp := True;
                end;
            end;
        end;
    end;

    if PickedUp then
    begin
        if DebugTrace then
            AppendToEventLog (Self.FullName(), 'Picked up');

        if st.ArmedForReset then
        begin
            ActiveCircuit.ControlQueue.Delete(LastEventHandle);
            st.ArmedForReset := FALSE;
        end;

        if not st.ArmedForOpen then
        begin
            st.Target := Format(_('21 %.3f pu dist'), [min_distance]);
            for i := 0 to pred(Targets.Count) do
                st.Target += ' ' + Targets[i];

            LastEventHandle := ActiveCircuit.ControlQueue.Push(DefiniteTimeDelay + MechanicalDelay, CTRL_OPEN, 0, Self);
            st.ArmedForOpen := TRUE;
            if st.OperationCount <= NumReclose then
            begin
                LastEventHandle := ActiveCircuit.ControlQueue.Push(DefiniteTimeDelay + MechanicalDelay + RecloseIntervals[st.OperationCount], CTRL_CLOSE, 0, Self);
                st.ArmedForClose := TRUE;
            end;
        end;

        Targets.Free();
    end
    else
    begin  // not picked up; reset if necessary
        if (st.OperationCount > 1) and (st.ArmedForReset = FALSE) then
        begin // this implements the reset, whether picked up or not
            st.ArmedForReset := TRUE;
            LastEventHandle := ActiveCircuit.ControlQueue.Push(ResetTime, CTRL_RESET, 0, Self);
        end;
        if st.ArmedForOpen then
        begin // this implements the drop-out, if picked up
            st.ArmedForOpen := FALSE;
            st.ArmedForClose := FALSE;
        end;
    end;
end;

procedure TRelayObj.TD21Logic();
var
    i, j: Integer;
    Vloop, Iloop, Zhsd, Zdir, Uhsd, Uref, Ires, kIres: Complex;
    i2, i2fault, min_distance, fault_distance, Uref2, Uhsd2, dt: Double;
    Targets: TStringList = NIL;
    PickedUp, FaultDetected: Boolean;
    ib, iv, ii: Integer;
    st: PPhaseState;
begin
    st := @phaseState[0];

    // Per-phase trip and lockout don't apply. 3-Phase trip only.
    dt := ActiveCircuit.Solution.DynaVars.h;
    if dt > 0.0 then
    begin
        if dt > 1.0 / ActiveCircuit.Solution.Frequency() then
            DoErrorMsg(Format(_('Relay: "%s"'), [Name]), _('Has type TD21 with time step greater than one cycle.'), _('Reduce time step, or change type to Distance.'), 388);

        i := round (1.0 / 60.0 / dt + 0.5);
        if i > td21_pt then
        begin
            td21_i := 0; // ring buffer index to be incremented before actual use
            td21_pt := i;
            td21_quiet := td21_pt + 1;
            td21_stride := 2 * FNphases;
            ReAllocMem(td21_h, SizeOf(td21_h[1]) * td21_stride * td21_pt);
            ReAllocMem(td21_dV, SizeOf(td21_dV[1]) * FNphases);
            ReAllocMem(td21_Uref, SizeOf(td21_Uref[1]) * FNphases);
            ReAllocMem(td21_dI, SizeOf(td21_dI[1]) * FNphases);
            if DebugTrace then
                AppendToEventLog(self.FullName(), Format(_('TD21 prep %d phases, %.3g dt, %d points, %d elements'), [FNPhases, dt, td21_pt, td21_stride * td21_pt]));
        end;
    end;

    if st.LockedOut then
        Exit;

    FaultDetected := False;
    MonitoredElement.GetCurrents(cBuffer);

    if Dist_Reverse then
        for i := 1 to MonitoredElement.NPhases do
            cBuffer[i+CondOffset] := -cBuffer[i+CondOffset];

    i2fault := PhPickup * PhPickup;
    for i := 1 to MonitoredElement.Nphases do
    begin
        i2 := cabs2 (cBuffer[i+CondOffset]);
        if i2 > i2fault then
            FaultDetected := True;
    end;

    if DebugTrace then
        AppendToEventLog(Self.FullName(), Format(
            'FaultDetected=%s',
            [BoolToStr(FaultDetected)]
        ));

    MonitoredElement.GetTermVoltages(MonitoredElementTerminal, cvBuffer);
    if td21_i < 1 then
    begin
        if DebugTrace then
            AppendToEventLog (Self.FullName(), 'Initialize cqueue');

        for i := 1 to td21_pt do
        begin
            ib := (i - 1) * td21_stride;
            for j := 1 to MonitoredElement.Nphases do
            begin
                iv := ib + j;
                td21_h[iv] := cvBuffer[j];
                ii := ib + MonitoredElement.Nphases + j;
                td21_h[ii] := cBuffer[j+CondOffset];
            end;
        end;
        td21_i := 1;
    end;

    td21_next := (td21_i mod td21_pt) + 1;  // this points to the oldest sample, and the next write location

    // calculate the differential currents and voltages
    ib := (td21_next - 1) * td21_stride;
    for j := 1 to MonitoredElement.Nphases do
    begin
        iv := ib + j;
        td21_Uref[j] := td21_h[iv];
        td21_dV[j] := cvBuffer[j] - td21_h[iv];
        ii := ib + MonitoredElement.Nphases + j;
        td21_dI[j] := cBuffer[j+CondOffset] - td21_h[ii];
    end;

    // do the relay processing
    if ActiveCircuit.Solution.DynaVars.IterationFlag < 1 then
    begin
        ib := (td21_i - 1) * td21_stride;
        for j := 1 to MonitoredElement.Nphases do
        begin
            iv := ib + j;
            td21_h[iv] := cvBuffer[j];
            ii := ib + MonitoredElement.Nphases + j;
            td21_h[ii] := cBuffer[j+CondOffset];
        end;
        td21_i := td21_next;

        if td21_quiet > 0 then
            dec(td21_quiet);
    end;

    if td21_quiet <= 0 then
    begin  // one cycle since we started, or since the last operation
        PickedUp := False;
        min_distance := 1.0e30;
        Ires := 0;
        for i := 1 to MonitoredElement.Nphases do
            Ires += td21_dI[i];

        kIres := Dist_K0 * Ires;
        for i := 1 to MonitoredElement.NPhases do
        begin
            for j := i to MonitoredElement.NPhases do
            begin
                if (i = j) then
                begin
                    Uref := td21_Uref[i];
                    Vloop := td21_dV[i];
                    Iloop := td21_dI[i] + kIres;
                    Zhsd := Dist_Z1 * Mground; // not Dist_Z0 because it's included in Dist_K0
                end
                else
                begin
                    Uref := td21_Uref[i] - td21_Uref[j];
                    Vloop := td21_dV[i] - td21_dV[j];
                    Iloop := td21_dI[i] - td21_dI[j];
                    Zhsd := Dist_Z1 * Mphase;
                end;

                i2 := cabs2 (Iloop);
                Uref2 := cabs2 (Uref);
                if FaultDetected and (i2 > 0.1) and (Uref2 > 0.1) then
                begin
                    Zdir := -(Vloop / Iloop);
                    if DebugTrace then
                        AppendToEventLog(Self.FullName(), Format('Zhsd[%d,%d]=%.4f+j%.4f, Zdir=%.4f+j%.4f', [i, j, Zhsd.re, Zhsd.im, Zdir.re, Zdir.im]));

                    if (Zdir.re > 0.0) and (Zdir.im > 0.0) then
                    begin
                        Uhsd := Zhsd * Iloop - Vloop;
                        Uhsd2 := cabs2 (Uhsd);
                        if DebugTrace then
                            AppendToEventLog(Self.FullName(), Format('     Uhsd=%.2f, Uref=%.2f', [cabs(Uhsd), cabs(Uref)]));

                        if Uhsd2 / Uref2 > 1.0 then
                        begin // this loop trips
                            if not PickedUp then
                            begin
                                Targets := TStringList.Create();
                                Targets.Sorted := True;
                            end;
                            if (i = j) then
                                Targets.Add(Format('G%d', [i]))
                            else
                                Targets.Add(Format('P%d%d', [i, j]));

                            fault_distance := 1.0 / sqrt(Uhsd2 / Uref2);
                            if fault_distance < min_distance then
                                min_distance := fault_distance;

                            PickedUp := True;
                        end;
                    end;
                end;
            end;
        end;

        if PickedUp then
        begin
            if DebugTrace then
                AppendToEventLog (Self.FullName(), 'Picked up');

            if st.ArmedForReset then
            begin
                ActiveCircuit.ControlQueue.Delete(LastEventHandle);
                st.ArmedForReset := FALSE;
                if DebugTrace then
                    AppendToEventLog(Self.FullName(), 'Dropping last event.');
            end;

            if not st.ArmedForOpen then
            begin
                st.Target := Format('TD21 %.3f pu dist', [min_distance]);
                for i := 0 to pred(Targets.Count) do
                    st.Target += ' ' + Targets[i];

                LastEventHandle := ActiveCircuit.ControlQueue.Push(DefiniteTimeDelay + MechanicalDelay, CTRL_OPEN, 0, Self);
                if DebugTrace then
                    AppendToEventLog(Self.FullName(), Format('Pushing trip event for %.3f', [ActiveCircuit.Solution.DynaVars.t + DefiniteTimeDelay + MechanicalDelay]));

                st.ArmedForOpen := TRUE;

                if st.OperationCount <= NumReclose then
                begin
                    LastEventHandle := ActiveCircuit.ControlQueue.Push(DefiniteTimeDelay + MechanicalDelay + RecloseIntervals[st.OperationCount], CTRL_CLOSE, 0, Self);
                    if DebugTrace then
                        AppendToEventLog (Self.FullName(), Format('Pushing reclose event for %.3f', [ActiveCircuit.Solution.DynaVars.t + DefiniteTimeDelay + MechanicalDelay + RecloseIntervals[st.OperationCount]]));
                    st.ArmedForClose := TRUE;
                end;
            end;

            Targets.Free();
        end;

        if not FaultDetected then
        begin  // not picked up; reset if necessary
            if (st.OperationCount > 1) and (not st.ArmedForReset) then
            begin // this implements the reset, whether picked up or not
                st.ArmedForReset := TRUE;
                LastEventHandle := ActiveCircuit.ControlQueue.Push(ResetTime, CTRL_RESET, 0, Self);

                if DebugTrace then
                    AppendToEventLog(Self.FullName(), Format('Pushing reset event for %.3f', [ActiveCircuit.Solution.DynaVars.t + ResetTime]));
            end;

            if st.ArmedForOpen then
            begin
                td21_quiet := td21_pt + 1;
                st.ArmedForOpen := FALSE;
                st.ArmedForClose := FALSE;
                if DebugTrace then
                    AppendToEventLog(Self.FullName(), Format('Dropping out at %.3f', [ActiveCircuit.Solution.DynaVars.t]));
            end;
        end;
    end; // td21_quiet
end;

function TRelayObj.GetControlPower(): Complex;
// Get power to control based on active power
var
    i, k :Integer;
    // S: Complex;
    Vph, V012: Complex3;
    Iph, I012: Complex3;
begin
    if MonitoredElement.NPhases < 3 then
    begin
        // just take the total power (works also for 1ph elements with 2 conductors)
        Result := MonitoredElement.Power(MonitoredElementTerminal);
        Exit;
    end;

    MonitoredElement.GetCurrents(cBuffer);
    MonitoredElement.GetTermVoltages(MonitoredElementTerminal, cvBuffer);

    for i := 1 to 3 do
    begin
        k := (MonitoredElementTerminal - 1) * MonitoredElement.NConds() + i;
        Iph[i] := cBuffer[k];
        Vph[i] := cvBuffer[i];
    end;

    Phase2SymComp(@Iph, @I012);
    Phase2SymComp(@Vph, @V012);

    Result := (V012[2] * cong(I012[2])) * 0.003;  // Convert to kilo
end;

procedure TRelayObj.DirectionalOvercurrentLogic();
var
    i: Integer;
    TripTime, TimeTest: Double;
    cmag, Cangle: Double;
    ControlPower: Complex;
    st: PPhaseState;
begin
    for i := High(phaseState) downto 1 do
    begin
        if PresentStates[i] = CTRL_CLOSE then
            Break; // Continue sampling if at least one phase is closed.
        if i = 1 then
            Exit;  // Exit sampling if none of the phases is closed.
    end;

    st := @phaseState[0];

    // Identify net balanced power flow.
    if DOC_P1Blocking then
    begin
        ControlPower := GetControlPower();
        if ControlPower.re >= 0.0 then // Forward Power
        begin
            if st.ArmedForOpen then
            begin
                // If net balanced active power is forward, disarm trip and set for reset
                LastEventHandle := ActiveCircuit.ControlQueue.Push(ResetTime, CTRL_RESET, 0, self);
                st.ArmedForOpen := FALSE;
                st.ArmedForClose := FALSE;
                if DebugTrace then
                    AppendToEventLog(Self.FullName(), Format('DOC - Reset on Forward Net Balanced Active Power: %.2f kW', [ControlPower.re]));
            end
            else
            begin
                if DebugTrace then
                    AppendToEventLog(Self.FullName(), Format('DOC - Forward Net Balanced Active Power: %.2f kW. DOC Element blocked.', [ControlPower.re]));
            end;
            Exit; // Do not evaluate trip if power is forward.
        end;
    end;

    TripTime := -1.0;

    MonitoredElement.GetCurrents(cBuffer);
    MonitoredElement.GetTermVoltages(MonitoredElementTerminal, cvBuffer);

    // Shift angle to cBuffer to be relative to cvBuffer
    for i := (1 + CondOffset) to (MonitoredElement.NPhases + CondOffset) do
        cBuffer[i] := PDegToComplex(Cabs(cBuffer[i]), CDAng(cBuffer[i]) - CDAng(cvBuffer[i - CondOffset]));

    for i := (1 + CondOffset) to (MonitoredElement.NPhases + CondOffset) do
    begin
        TimeTest := -1.0;
        cmag := Cabs(cBuffer[i]);
        Cangle := Cdang(cBuffer[i]);

        if (DOC_TiltAngleLow = 90.0) or (DOC_TiltAngleLow = 270.0) then
        begin
            if cBuffer[i].re <= -1 * DOC_TripSetLow then
            begin
                if (DOC_TripSetMag > 0.0) then
                begin // Circle Specified.
                    if cmag <= DOC_TripSetMag then
                    begin // Within the Circle
                        if DOC_TripSetHigh > 0.0 then // High Straight-Line Specified.
                        begin
                            if (DOC_TiltAngleHigh = 90.0) or (DOC_TiltAngleHigh = 270.0) then
                            begin
                                if cBuffer[i].re < -1 * DOC_TripSetHigh then
                                begin // Left-side of High Straight-Line
                                    if DefiniteTimeDelay > 0.0 then
                                        TimeTest := DefiniteTimeDelay
                                    else
                                    if PhCurve <> NIL then
                                        TimeTest := TDPh * PhCurve.GetTCCTime(cmag / PhPickup)
                                    else
                                    if DefiniteTimeDelay = 0.0 then
                                        TimeTest := DefiniteTimeDelay;
                                end
                                else
                                begin  // Right-Side of High Straight-Line
                                    if DOC_DelayInner > 0.0 then
                                        TimeTest := DOC_DelayInner
                                    else
                                    if DOC_PhaseCurveInner <> NIL then
                                        TimeTest := DOC_TDPhaseInner * DOC_PhaseCurveInner.GetTCCTime(cmag / DOC_PhaseTripInner)
                                    else
                                    if DOC_DelayInner = 0.0 then
                                        TimeTest := DefiniteTimeDelay;
                                end;
                            end
                            else
                            begin
                                if cBuffer[i].im < Tan(DegToRad(DOC_TiltAngleHigh)) * (cBuffer[i].re + DOC_TripSetHigh) then
                                begin // Left-side of High Straight-Line
                                    if DefiniteTimeDelay > 0.0 then
                                        TimeTest := DefiniteTimeDelay
                                    else
                                    if PhCurve <> NIL then
                                        TimeTest := TDPh * PhCurve.GetTCCTime(cmag / PhPickup)
                                    else
                                    if DefiniteTimeDelay = 0.0 then
                                        TimeTest := DefiniteTimeDelay;
                                end
                                else
                                begin // Right-Side of High Straight-Line
                                    if DOC_DelayInner > 0.0 then
                                        TimeTest := DOC_DelayInner
                                    else
                                    if DOC_PhaseCurveInner <> NIL then
                                        TimeTest := DOC_TDPhaseInner * DOC_PhaseCurveInner.GetTCCTime(cmag / DOC_PhaseTripInner)
                                    else
                                    if DOC_DelayInner = 0.0 then
                                        TimeTest := DefiniteTimeDelay;
                                end;
                            end;
                        end
                        else
                        begin // High Straight-Line Not Specified.
                            if DOC_DelayInner > 0.0 then
                                TimeTest := DOC_DelayInner
                            else
                            if DOC_PhaseCurveInner <> NIL then
                                TimeTest := DOC_TDPhaseInner * DOC_PhaseCurveInner.GetTCCTime(cmag / DOC_PhaseTripInner)
                            else
                            if DOC_DelayInner = 0.0 then
                                TimeTest := DefiniteTimeDelay;
                        end;
                    end
                    else
                    begin // Out of the Circle
                        if DefiniteTimeDelay > 0.0 then
                            TimeTest := DefiniteTimeDelay
                        else
                        if PhCurve <> NIL then
                            TimeTest := TDPh * PhCurve.GetTCCTime(cmag / PhPickup)
                        else
                        if DefiniteTimeDelay = 0.0 then
                            TimeTest := DefiniteTimeDelay;
                    end;
                end
                else
                begin // Circle not Specified
                    if DOC_TripSetHigh > 0.0 then
                    begin // High Straight-Line Specified.
                        if (DOC_TiltAngleHigh = 90.0) or (DOC_TiltAngleHigh = 270.0) then
                        begin
                            if cBuffer[i].re < -1 * DOC_TripSetHigh then
                            begin // Left-side of High Straight-Line
                                if DefiniteTimeDelay > 0.0 then
                                    TimeTest := DefiniteTimeDelay
                                else
                                if PhCurve <> NIL then
                                    TimeTest := TDPh * PhCurve.GetTCCTime(cmag / PhPickup)
                                else
                                if DefiniteTimeDelay = 0.0 then
                                    TimeTest := DefiniteTimeDelay;
                            end
                            else
                            begin  // Right-Side of High Straight-Line
                                if DOC_DelayInner > 0.0 then
                                    TimeTest := DOC_DelayInner
                                else
                                if DOC_PhaseCurveInner <> NIL then
                                    TimeTest := DOC_TDPhaseInner * DOC_PhaseCurveInner.GetTCCTime(cmag / DOC_PhaseTripInner)
                                else
                                if DOC_DelayInner = 0.0 then
                                    TimeTest := DefiniteTimeDelay;
                            end;
                        end
                        else
                        begin
                            if cBuffer[i].im < Tan(DegToRad(DOC_TiltAngleHigh)) * (cBuffer[i].re + DOC_TripSetHigh) then
                            begin // Left-side of High Straight-Line
                                if DefiniteTimeDelay > 0.0 then
                                    TimeTest := DefiniteTimeDelay
                                else
                                if PhCurve <> NIL then
                                    TimeTest := TDPh * PhCurve.GetTCCTime(cmag / PhPickup)
                                else
                                if DefiniteTimeDelay = 0.0 then
                                    TimeTest := DefiniteTimeDelay;
                            end
                            else
                            begin // Right-Side of High Straight-Line
                                if DOC_DelayInner > 0.0 then
                                    TimeTest := DOC_DelayInner
                                else
                                if DOC_PhaseCurveInner <> NIL then
                                    TimeTest := DOC_TDPhaseInner * DOC_PhaseCurveInner.GetTCCTime(cmag / DOC_PhaseTripInner)
                                else
                                if DOC_DelayInner = 0.0 then
                                    TimeTest := DefiniteTimeDelay;
                            end;
                        end;
                    end
                    else
                    begin  // High Straight-Line Not Specified.
                        if DefiniteTimeDelay > 0.0 then
                            TimeTest := DefiniteTimeDelay
                        else
                        if PhCurve <> NIL then
                            TimeTest := TDPh * PhCurve.GetTCCTime(cmag / PhPickup)
                        else
                        if DefiniteTimeDelay = 0.0 then
                            TimeTest := DefiniteTimeDelay;
                    end;
                end;
            end;
        end
        else
        begin // 90, 270
            if cBuffer[i].im < Tan(DegToRad(DOC_TiltAngleLow)) * (cBuffer[i].re + DOC_TripSetLow) then
            begin
                if DOC_TripSetMag > 0.0 then
                begin // Circle Specified.
                    if cmag <= DOC_TripSetMag then
                    begin // Within the Circle
                        if DOC_TripSetHigh > 0.0 then // High Straight-Line Specified.
                        begin
                            if (DOC_TiltAngleHigh = 90.0) or (DOC_TiltAngleHigh = 270.0) then
                            begin
                                if cBuffer[i].re < -1 * DOC_TripSetHigh then
                                begin // Left-side of High Straight-Line
                                    if DefiniteTimeDelay > 0.0 then
                                        TimeTest := DefiniteTimeDelay
                                    else
                                    if PhCurve <> NIL then
                                        TimeTest := TDPh * PhCurve.GetTCCTime(cmag / PhPickup)
                                    else
                                    if DefiniteTimeDelay = 0.0 then
                                        TimeTest := DefiniteTimeDelay;
                                end
                                else
                                begin  // Right-Side of High Straight-Line
                                    if DOC_DelayInner > 0.0 then
                                        TimeTest := DOC_DelayInner
                                    else
                                    if DOC_PhaseCurveInner <> NIL then
                                        TimeTest := DOC_TDPhaseInner * DOC_PhaseCurveInner.GetTCCTime(cmag / DOC_PhaseTripInner)
                                    else
                                    if DOC_DelayInner = 0.0 then
                                        TimeTest := DefiniteTimeDelay;
                                end;
                            end
                            else
                            begin
                                if cBuffer[i].im < Tan(DegToRad(DOC_TiltAngleHigh)) * (cBuffer[i].re + DOC_TripSetHigh) then
                                begin // Left-side of High Straight-Line
                                    if DefiniteTimeDelay > 0.0 then
                                        TimeTest := DefiniteTimeDelay
                                    else
                                    if PhCurve <> NIL then
                                        TimeTest := TDPh * PhCurve.GetTCCTime(cmag / PhPickup)
                                    else
                                    if DefiniteTimeDelay = 0.0 then
                                        TimeTest := DefiniteTimeDelay;
                                end
                                else
                                begin // Right-Side of High Straight-Line
                                    if DOC_DelayInner > 0.0 then
                                        TimeTest := DOC_DelayInner
                                    else
                                    if DOC_PhaseCurveInner <> NIL then
                                        TimeTest := DOC_TDPhaseInner * DOC_PhaseCurveInner.GetTCCTime(cmag / DOC_PhaseTripInner)
                                    else
                                    if DOC_DelayInner = 0.0 then
                                        TimeTest := DefiniteTimeDelay;
                                end;
                            end;
                        end
                        else
                        begin // High Straight-Line Not Specified.

                            if DOC_DelayInner > 0.0 then
                                TimeTest := DOC_DelayInner
                            else
                            if DOC_PhaseCurveInner <> NIL then
                                TimeTest := DOC_TDPhaseInner * DOC_PhaseCurveInner.GetTCCTime(cmag / DOC_PhaseTripInner)
                            else
                            if DOC_DelayInner = 0.0 then
                                TimeTest := DefiniteTimeDelay;
                        end;
                    end
                    else
                    begin // Out of the Circle
                        if DefiniteTimeDelay > 0.0 then
                            TimeTest := DefiniteTimeDelay
                        else
                        if PhCurve <> NIL then
                            TimeTest := TDPh * PhCurve.GetTCCTime(cmag / PhPickup)
                        else
                        if DefiniteTimeDelay = 0.0 then
                            TimeTest := DefiniteTimeDelay;
                    end;
                end
                else
                begin // Circle not Specified
                    if DOC_TripSetHigh > 0.0 then
                    begin // High Straight-Line Specified.
                        if (DOC_TiltAngleHigh = 90.0) or (DOC_TiltAngleHigh = 270.0) then
                        begin
                            if cBuffer[i].re < -1 * DOC_TripSetHigh then
                            begin // Left-side of High Straight-Line

                                if DefiniteTimeDelay > 0.0 then
                                    TimeTest := DefiniteTimeDelay
                                else
                                if PhCurve <> NIL then
                                    TimeTest := TDPh * PhCurve.GetTCCTime(cmag / PhPickup)
                                else
                                if DefiniteTimeDelay = 0.0 then
                                    TimeTest := DefiniteTimeDelay;
                            end
                            else
                            begin  // Right-Side of High Straight-Line
                                if DOC_DelayInner > 0.0 then
                                    TimeTest := DOC_DelayInner
                                else
                                if DOC_PhaseCurveInner <> NIL then
                                    TimeTest := DOC_TDPhaseInner * DOC_PhaseCurveInner.GetTCCTime(cmag / DOC_PhaseTripInner)
                                else
                                if DOC_DelayInner = 0.0 then
                                    TimeTest := DefiniteTimeDelay;
                            end;
                        end
                        else
                        begin
                            if cBuffer[i].im < Tan(DegToRad(DOC_TiltAngleHigh)) * (cBuffer[i].re + DOC_TripSetHigh) then
                            begin // Left-side of High Straight-Line
                                if DefiniteTimeDelay > 0.0 then
                                    TimeTest := DefiniteTimeDelay
                                else
                                if PhCurve <> NIL then
                                    TimeTest := TDPh * PhCurve.GetTCCTime(cmag / PhPickup)
                                else
                                if DefiniteTimeDelay = 0.0 then
                                    TimeTest := DefiniteTimeDelay;
                            end
                            else
                            begin // Right-Side of High Straight-Line
                                if DOC_DelayInner > 0.0 then
                                    TimeTest := DOC_DelayInner
                                else
                                if DOC_PhaseCurveInner <> NIL then
                                    TimeTest := DOC_TDPhaseInner * DOC_PhaseCurveInner.GetTCCTime(cmag / DOC_PhaseTripInner)
                                else
                                if DOC_DelayInner = 0.0 then
                                    TimeTest := DefiniteTimeDelay;
                            end;
                        end;
                    end
                    else
                    begin  // High Straight-Line Not Specified.
                        if DefiniteTimeDelay > 0.0 then
                            TimeTest := DefiniteTimeDelay
                        else
                        if PhCurve <> NIL then
                            TimeTest := TDPh * PhCurve.GetTCCTime(cmag / PhPickup)
                        else
                        if DefiniteTimeDelay = 0.0 then
                            TimeTest := DefiniteTimeDelay;
                    end;
                end;
            end
            else
            begin
                // There might be an intersection between Straight Line Low and High depending on their angles.
                // Straight Line High takes precedence.
                if DOC_TripSetHigh > 0.0 then
                begin
                    if (DOC_TiltAngleHigh = 90.0) or (DOC_TiltAngleHigh = 270.0) then
                    begin
                        if cBuffer[i].re < -1 * DOC_TripSetHigh then
                        begin // Left-side of High Straight-Line
                            if DefiniteTimeDelay > 0.0 then
                                TimeTest := DefiniteTimeDelay
                            else
                            if PhCurve <> NIL then
                                TimeTest := TDPh * PhCurve.GetTCCTime(cmag / PhPickup)
                            else
                            if DefiniteTimeDelay = 0.0 then
                                TimeTest := DefiniteTimeDelay;
                        end
                    end
                    else
                    begin
                        if cBuffer[i].im < Tan(DegToRad(DOC_TiltAngleHigh)) * (cBuffer[i].re + DOC_TripSetHigh) then
                        begin // Left-side of High Straight-Line
                            if DefiniteTimeDelay > 0.0 then
                                TimeTest := DefiniteTimeDelay
                            else
                            if PhCurve <> NIL then
                                TimeTest := TDPh * PhCurve.GetTCCTime(cmag / PhPickup)
                            else
                            if DefiniteTimeDelay = 0.0 then
                                TimeTest := DefiniteTimeDelay;
                        end
                    end;
                end;
            end;
        end;

        if (TimeTest >= 0.0) then
        begin
            if DebugTrace then
                AppendToEventLog(Self.FullName(), Format('Directional Overcurrent - Phase %d Trip: Mag=%.5g, Ang=%.5g, Time=%.5g', [i - CondOffset, cmag, Cangle, TimeTest]));
            if TripTime < 0.0 then
                TripTime := TimeTest
            else
                TripTime := Min(TripTime, TimeTest);
        end;
    end;

    if TripTime >= 0.0 then
    begin
        if not st.ArmedForOpen then // Then arm for an open operation
        begin
            st.Target := 'DOC';
            LastEventHandle := ActiveCircuit.ControlQueue.Push(TripTime + MechanicalDelay, CTRL_OPEN, 0, Self);
            if st.OperationCount <= NumReclose then
                LastEventHandle := ActiveCircuit.ControlQueue.Push(TripTime + MechanicalDelay + RecloseIntervals[st.OperationCount], CTRL_CLOSE, 0, Self);
            st.ArmedForOpen := TRUE;
            st.ArmedForClose := TRUE;
        end;
    end
    else
    begin
        if st.ArmedForOpen then // If current dropped below pickup, disarm trip and set for reset
        begin
            LastEventHandle := ActiveCircuit.ControlQueue.Push(ResetTime, CTRL_RESET, 0, Self);
            st.ArmedForOpen := FALSE;
            st.ArmedForClose := FALSE;
        end;
    end;
end;

procedure TRelayObj.RevPowerLogic();
var
    S: Complex;
    st: PPhaseState;
begin
    // Per-phase trip and lockout don't apply. 3-Phase trip only.
    st := @phaseState[0];

    S := MonitoredElement.Power(MonitoredElementTerminal);
    if S.re < 0.0 then
    begin
        if Abs(S.Re) > PhInst * 1000.0 then
        begin
            if not st.ArmedForOpen then  // push the trip operation and arm to trip
            begin
                st.Target := 'Rev P';
                LastEventHandle := ActiveCircuit.ControlQueue.Push(DefiniteTimeDelay + MechanicalDelay, CTRL_OPEN, 0, Self);
                st.OperationCount := NumReclose + 1;  // force a lockout
                st.ArmedForOpen := TRUE;
            end
        end
        else
        if st.ArmedForOpen then    // We became unarmed, so reset and disarm
        begin
            LastEventHandle := ActiveCircuit.ControlQueue.Push(ResetTime, CTRL_RESET, 0, Self);
            st.ArmedForOpen := FALSE;
        end;
    end;
end;

procedure TRelayObj.VoltageLogic();
var
    i: Integer;
    VMax,
    Vmax_closed,
    Vmin,
    Vmin_closed,
    Vmag,
    OVTime,
    UVTime,
    TripTime: Double;
    st: PPhaseState;
begin
    // Per-phase trip and lockout don't apply. 3-Phase trip only.
    st := @phaseState[0];

    if st.LockedOut then
        Exit;

    //**** Fix so that fastest trip time applies ****
    MonitoredElement.GetTermVoltages(MonitoredElementTerminal, cBuffer);

    Vmin := 1.0E50;
    Vmax := 0.0;
    Vmin_closed := 1.0E50;
    Vmax_closed := 0.0;
    Vmag := -1.0;

    // NOTE (AltDSS): the original uses the controlled element's phases; if they
    // don't match and the controlled element has more phases, invalid memory accesses.
    for i := 1 to MonitoredElement.NPhases do
    begin
        Vmag := Cabs(cBuffer[i]);

        if PresentStates[i] = CTRL_CLOSE then
        begin
            if Vmag > Vmax_closed then
                Vmax_closed := Vmag;
            if Vmag < Vmin_closed then
                Vmin_closed := Vmag;
        end;

        if Vmag > Vmax then
            Vmax := Vmag;
        if Vmag < Vmin then
            Vmin := Vmag;
    end;

    // Convert to Per Unit
    Vmax := Vmax / Vbase;
    Vmin := Vmin / Vbase;
    Vmax_closed := Vmax_closed / Vbase;
    Vmin_closed := Vmin_closed / Vbase;

    TripTime := -1.0;
    OVTime := -1.0;
    UVTime := -1.0;

    // Check OverVoltage Trip, if any
    if (OVCurve <> nil) and (Vmag > 0.0) then
        OVTime := OVCurve.GetOVtime(Vmax_closed);

    // If OVTime > 0 then we have a OV trip
    if OVTime > 0.0 then
    begin
        TripTime := OVTime;
        if DebugTrace then
            AppendToEventLog(FullName(), Format('OV (3-Phase) Trip: Mag=%.3g, Time=%.3g', [Vmax_closed, OVTime]));
    end;

    // Check UV Trip, if any
    if (UVCurve <> nil) and (Vmag > 0.0) then
    begin
        UVTime := UVCurve.GetUVtime(Vmin_closed);
    end;

    // If UVTime > 0 then we have a UV trip
    if UVTime > 0.0 then
    begin
        if TripTime > 0.0 then
        begin
            TripTime := Min(TripTime, UVTime)   // Min of UV or OV time
        end
        else
        begin
            TripTime := UVTime;
        end;

        if DebugTrace then
            AppendToEventLog(FullName(), Format('UV (3-Phase) Trip: Mag=%.3g, Time=%.3g', [Vmin_closed, UVTime]));

    end;

    if TripTime > 0.0 then
    begin
        if st.ArmedForOpen and ((ActiveCircuit.Solution.DynaVars.t + TripTime + MechanicalDelay) < NextTripTime) then
        begin
            ActiveCircuit.ControlQueue.Delete(LastEventHandle);  // Delete last event from Queue
            st.ArmedForOpen := FALSE;  // force it to go through next IF
        end;

        if not st.ArmedForOpen then
        begin  // Then arm for an open operation
            if TripTime = UVTime then
            begin
                if TripTime = OVTime then
                    st.Target := 'UV + OV'
                else
                    st.Target := 'UV';
            end
            else
                st.Target := 'OV';

            NextTripTime := ActiveCircuit.Solution.DynaVars.t + TripTime + MechanicalDelay;
            LastEventHandle := ActiveCircuit.ControlQueue.Push(ActiveCircuit.Solution.DynaVars.intHour, NextTripTime, CTRL_OPEN, 0, Self);
            st.ArmedForOpen := TRUE;
        end;
    end
    else
    if (TripTime < 0.0) and (st.ArmedForOpen) then  // if voltage dropped below pickup, disarm and set for reset
    begin
        ActiveCircuit.ControlQueue.Delete(LastEventHandle);  // Delete last event from Queue
        NextTripTime := -1.0;
        LastEventHandle := ActiveCircuit.ControlQueue.Push(ResetTime, CTRL_RESET, 0, Self);
        st.ArmedForOpen := FALSE;
    end;


    // Present state is Open, Check for Voltage and then set reclose Interval
    if (st.OperationCount <= NumReclose) then
    begin
        if not st.ArmedForClose then
        begin
            if (Vmax > 0.9) then // OK if voltage > 90%
            begin
                LastEventHandle := ActiveCircuit.ControlQueue.Push(RecloseIntervals[st.OperationCount], CTRL_CLOSE, 0, Self);
                st.ArmedForClose := TRUE;
            end;
        end
        else // Armed, but check to see if voltage dropped before it reclosed and cancel action
        if Vmax < 0.9 then
            st.ArmedForClose := FALSE;
    end;
end;

procedure TRelayObj.NegSeq47Logic();
// Neg Seq voltage Relay
var
    NegSeqVoltageMag: Double;
    V012: array[1..3] of Complex;
    st: PPhaseState;
begin
    // Per-phase trip and lockout don't apply. 3-Phase trip only.
    st := @phaseState[0];

    MonitoredElement.GetTermVoltages(MonitoredElementTerminal, cBuffer);
    Phase2SymComp(cBuffer, pComplexArray(@V012)); // Phase to symmetrical components
    NegSeqVoltageMag := Cabs(V012[3]);
    if NegSeqVoltageMag >= PickupVolts47 then
    begin
        if not st.ArmedForOpen then  // push the trip operation and arm to trip
        begin
            st.Target := '-Seq V';
            LastEventHandle := ActiveCircuit.ControlQueue.Push(DefiniteTimeDelay + MechanicalDelay, CTRL_OPEN, 0, Self);
            st.OperationCount := NumReclose + 1;  // force a lockout
            st.ArmedForOpen := TRUE;
        end
    end
    else
    begin  // Less Than pickup value: reset if armed
        if st.ArmedForOpen then    // We became unarmed, so reset and disarm
        begin
            LastEventHandle := ActiveCircuit.ControlQueue.Push(ResetTime, CTRL_RESET, 0, Self);
            st.ArmedForOpen := FALSE;
        end;
    end;
end;

procedure TRelayObj.SyncState(fromObjToCtrl: Boolean = false);
var
    i: Integer;
    prevNPhases: Integer;
begin
    prevNPhases := stateNPhases;

    inherited SyncState(fromObjToCtrl);

    if prevNPhases = stateNPhases then
        Exit;

    // Resize our extra structures
    SetLength(phaseState, stateNPhases + 1);

    if prevNPhases > stateNPhases then
        Exit;

    for i := prevNPhases + 1 to stateNPhases do
        phaseState[i].Init();
end;

finalization
    ActionEnum.Free;
    StateEnum.Free;
    RelayTypeEnum.Free;
end.
