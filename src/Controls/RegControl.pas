unit RegControl;

// ----------------------------------------------------------
// Copyright (c) 2008-2015, Electric Power Research Institute, Inc.
// All rights reserved.
// ----------------------------------------------------------

//   12/4/2018  Added autotransformer control

//  A RegControl is a control element that is connected to a terminal of another
//  circuit element that must be a transformer.
//
//  A RegControl is defined by a New command:
//
//  New RegControl.Name=myname Transformer = name Terminal=[1,2,...] Controlledbus=name etc...
//
//  Transformer to be controlled must already exist.

interface

uses
    Classes,
    Command,
    ControlClass,
    ControlElem,
    DSSClass,
    CAPI_Types,
    UComplex, DSSUcomplex,
    ControlledTransformer,
    utilities;

type
{$SCOPEDENUMS ON}
    TRegControlPropLegacy = (
        INVALID = 0,
        transformer = 1,
        winding = 2,
        vreg = 3,
        band = 4,
        ptratio = 5,
        CTprim = 6,
        R = 7,
        X = 8,
        bus = 9,
        delay = 10,
        reversible = 11,
        revvreg = 12,
        revband = 13,
        revR = 14,
        revX = 15,
        tapdelay = 16,
        debugtrace = 17,
        maxtapchange = 18,
        inversetime = 19,
        tapwinding = 20,
        vlimit = 21,
        PTphase = 22,
        revThreshold = 23,
        revDelay = 24,
        revNeutral = 25,
        EventLog = 26,
        RemotePTRatio = 27,
        TapNum = 28,
        Reset = 29,
        LDC_Z = 30,
        rev_Z = 31,
        Cogen = 32,
        idle = 33,
        idleReverse = 34,
        idleForward = 35,
        fwdThreshold
    );
    TRegControlProp = (
        INVALID = 0,
        Transformer = 1,
        Winding = 2,
        VReg = 3,
        Band = 4,
        PTRatio = 5,
        CTPrim = 6,
        R = 7,
        X = 8,
        Bus = 9,
        Delay = 10,
        Reversible = 11,
        RevVReg = 12,
        RevBand = 13,
        RevR = 14,
        RevX = 15,
        TapDelay = 16,
        DebugTrace = 17,
        MaxTapChange = 18,
        InverseTime = 19,
        TapWinding = 20,
        VLimit = 21,
        PTPhase = 22,
        RevThreshold = 23,
        RevDelay = 24,
        RevNeutral = 25,
        EventLog = 26,
        RemotePTRatio = 27,
        TapNum = 28,
        Reset = 29,
        LDC_Z = 30,
        Rev_Z = 31,
        Cogen = 32,
        Idle = 33,
        IdleReverse = 34,
        IdleForward = 35,
        FwdThreshold
    );
{$SCOPEDENUMS OFF}

    TRegControl = class(TControlClass)
    PROTECTED
        Transf_Or_AutoTrans_ProxyClass: TProxyClass;

        procedure DefineProperties(); override;
    PUBLIC
        constructor Create(dssContext: TDSSContext);
        destructor Destroy; OVERRIDE;

        Function NewObject(const ObjName: String; Activate: Boolean = True): Pointer; OVERRIDE;
        function EndEdit(ptr: Pointer; const NumChanges: integer): Boolean; override;
    end;

    TRegControlObj = class(TControlElem)
    PUBLIC
        LastChange: Integer;

        RemotePTRatio,
        LDC_Z: Double;

        // Reverse Power Variables
        RevPowerThreshold, // W
        FwdPowerThreshold, // W
        revDelay,
        revLDC_Z: Double;

        InReverseMode: Boolean;
        ReversePending: Boolean;
        ReverseNeutral: LongBool;
        CogenEnabled: LongBool;
        InCogenMode: Boolean;
        IdleEnabled: Boolean;
        IdleReverseEnabled: Boolean;
        IdleForwardEnabled: Boolean;

        RevHandle: Integer;
        RevBackHandle: Integer;

        UsingRegulatedBus: Boolean;
        RegulatedBus: String;

        FPendingTapChange: Double;   // amount of tap change pending

        DebugTrace: LongBool;
        Armed: Boolean;
        TraceFile: TFileStream;

        TapWinding: Integer;

        FPTphase: Integer;
        ControlledPhase: Integer;

        ControlActionHandle: Integer;

        VBuffer, CBuffer: pComplexArray;

        procedure SetEnabled(Value: WordBool); OVERRIDE;

        function MinTap(): Double;
        function MaxTap(): Double;
        function TapIncrement(): Double;
        function NumTaps(): Integer;

        procedure RegWriteTraceRecord(TapChangeMade: Double);
        procedure RegWriteDebugRecord(S: String);
        function AtLeastOneTap(const ProposedChange: Double; Increment: Double): Double;
        function ComputeTimeDelay(Vavg: Double): Double;
        function GetControlVoltage(VBuffer: pComplexArray; Nphs: Integer; PTRatio: Double): Complex;
    PUBLIC
        TapLimitPerChange: Integer; // MaxTapChange

        InverseTime: LongBool; // IsInverseTime
        LDCActive: Boolean; // UseLineDrop
        IsReversible: LongBool; // UseReverseDrop

        TapDelay, // delay between taps // SubsequentDelay
        Vlimit, // VoltageLimit
        CTRating, // CT
        PTRatio, // PT
        Vreg, // TargetVoltage
        revVreg, // RevTargetVoltage
        Bandwidth, // BandVoltage
        revBandwidth, // RevBandVoltage
        R, // LineDropR
        X, // LineDropX
        revR, // RevLineDropR
        revX: Double; // RevLineDropX

        constructor Create(ParClass: TDSSClass; const RegControlName: String);
        destructor Destroy; OVERRIDE;
        procedure PropertySideEffects(Idx: Integer; previousIntVal: Integer; setterFlags: TDSSPropertySetterFlags); override;
        procedure MakeLike(OtherPtr: Pointer); override;
        procedure RecalcElementData(); OVERRIDE;
        procedure Sample(); OVERRIDE;    // Sample control quantities and set action times in Control Queue
        procedure DoPendingAction(const Code, ProxyHdl: Integer); OVERRIDE;   // Do the action that is pending from last sample
        procedure Reset(); OVERRIDE;  // Reset to initial defined state
        procedure MakePosSequence(); OVERRIDE;  // Make a positive Sequence Model
        procedure DumpProperties(F: TStream; Complete: Boolean; Leaf: Boolean = False); OVERRIDE;

        function Transformer(): TControlledTransformerObj;
        function TrWinding(): Integer; // Report Tapped winding
        function PendingTapChange(): Double;
        procedure SetPendingTapChange(const Value: Double);
        function VLimitActive(): Boolean;
        function TapNum(): Integer;
        procedure SetTapNum(const Value: Integer);
    end;

implementation

uses
    BufStream,
    DSSClassDefs,
    DSSGlobals,
    Circuit,
    Solution,
    CktElement,
    Sysutils,
    uCmatrix,
    MathUtil,
    Math,
    DSSHelper,
    DSSObjectHelper,
    TypInfo;

type
    TObj = TRegControlObj;
    TProp = TRegControlProp;
    TPropLegacy = TRegControlPropLegacy;

const
    NumPropsThisClass = Ord(High(TProp));

    // AVGPHASES = -1;
    MAXPHASE = -2;
    MINPHASE = -3;

    ACTION_TAPCHANGE = 0;
    ACTION_REVERSE = 1;
var
    PropInfo: Pointer = NIL;
    PropInfoLegacy: Pointer = NIL;    
    PhaseEnum: TDSSEnum;

constructor TRegControl.Create(dssContext: TDSSContext);
begin
    if PropInfo = NIL then
    begin
        PropInfo := TypeInfo(TProp);
        PropInfoLegacy := TypeInfo(TPropLegacy);
        PhaseEnum := TDSSEnum.Create('RegControl: Phase Selection', True, 2, 2, 
            ['min', 'max'], [-3, -2]);
        PhaseEnum.Hybrid := True;
    end;

    Transf_Or_AutoTrans_ProxyClass := TProxyClass.Create(dssContext, ['Transformer', 'AutoTrans']);

    inherited Create(dssContext, REG_CONTROL, 'RegControl');
end;

destructor TRegControl.Destroy;
begin
    Transf_Or_AutoTrans_ProxyClass.Free;
    inherited Destroy;
end;

procedure SetTapNum(obj: TObj; Value: Integer);
begin
    obj.SetTapNum(Value);
end;

function GetTapNum(obj: TObj): Integer;
begin
    Result := obj.TapNum();
end;

procedure DoReset(obj: TObj);
begin
    // force a reset
    obj.Reset();
    //PropertyValue(29) := 'n'; // so it gets reported properly
end;

procedure TRegControl.DefineProperties();
var 
    obj: TObj = NIL; // NIL (0) on purpose
begin
    Numproperties := NumPropsThisClass;
    CountPropertiesAndAllocate();
    PopulatePropertyNames(0, NumPropsThisClass, PropInfo, PropInfoLegacy);

    // enum properties
    PropertyType[ord(TProp.PTphase)] := TPropertyType.MappedStringEnumProperty;
    PropertyOffset[ord(TProp.PTphase)] := PtrInt(@obj.FPTPhase);
    PropertyOffset2[ord(TProp.PTphase)] := PtrInt(PhaseEnum);

    // object reference
    PropertyType[ord(TProp.transformer)] := TPropertyType.DSSObjectReferenceProperty;
    PropertyOffset[ord(TProp.transformer)] := PtrInt(@obj.controlledElement);
    PropertyOffset2[ord(TProp.transformer)] := PtrInt(Transf_Or_AutoTrans_ProxyClass);
    PropertyWriteFunction[ord(TProp.transformer)] := @SetObjControlledElement;
    PropertyFlags[ord(TProp.transformer)] := [TPropertyFlag.WriteByFunction, TPropertyFlag.CheckForVar, TPropertyFlag.Required];

    // double property, as Pascal property
    PropertyType[ord(TProp.TapNum)] := TPropertyType.IntegerProperty;
    PropertyOffset[ord(TProp.TapNum)] := 1;
    PropertyWriteFunction[ord(TProp.TapNum)] := @SetTapNum;
    PropertyReadFunction[ord(TProp.TapNum)] := @GetTapNum;
    PropertyFlags[ord(TProp.TapNum)] := [TPropertyFlag.WriteByFunction, TPropertyFlag.ReadByFunction];

    // boolean properties
    PropertyType[ord(TProp.reversible)] := TPropertyType.BooleanProperty;
    PropertyType[ord(TProp.debugtrace)] := TPropertyType.BooleanProperty;
    PropertyType[ord(TProp.inversetime)] := TPropertyType.BooleanProperty;
    PropertyType[ord(TProp.revNeutral)] := TPropertyType.BooleanProperty;
    PropertyType[ord(TProp.EventLog)] := TPropertyType.BooleanProperty;
    PropertyType[ord(TProp.Cogen)] := TPropertyType.BooleanProperty;
    PropertyType[ord(TProp.Idle)] := TPropertyType.BooleanProperty;
    PropertyType[ord(TProp.IdleForward)] := TPropertyType.BooleanProperty;
    PropertyType[ord(TProp.IdleReverse)] := TPropertyType.BooleanProperty;
    PropertyOffset[ord(TProp.reversible)] := PtrInt(@obj.IsReversible);
    PropertyOffset[ord(TProp.debugtrace)] := PtrInt(@obj.DebugTrace);
    PropertyOffset[ord(TProp.inversetime)] := PtrInt(@obj.Inversetime);
    PropertyOffset[ord(TProp.revNeutral)] := PtrInt(@obj.ReverseNeutral);
    PropertyOffset[ord(TProp.EventLog)] := PtrInt(@obj.ShowEventLog);
    PropertyOffset[ord(TProp.Cogen)] := PtrInt(@obj.CogenEnabled);
    PropertyOffset[ord(TProp.Idle)] := PtrInt(@obj.IdleEnabled);
    PropertyOffset[ord(TProp.IdleForward)] := PtrInt(@obj.IdleForwardEnabled);
    PropertyOffset[ord(TProp.IdleReverse)] := PtrInt(@obj.IdleReverseEnabled);

    // integer properties
    PropertyType[ord(TProp.winding)] := TPropertyType.IntegerProperty;
    PropertyOffset[ord(TProp.winding)] := PtrInt(@obj.ElementTerminal);
    PropertyFlags[ord(TProp.winding)] := [TPropertyFlag.NonNegative, TPropertyFlag.NonZero];

    PropertyType[ord(TProp.maxtapchange)] := TPropertyType.IntegerProperty;
    PropertyOffset[ord(TProp.maxtapchange)] := PtrInt(@obj.TapLimitPerChange);

    PropertyType[ord(TProp.tapwinding)] := TPropertyType.IntegerProperty;
    PropertyOffset[ord(TProp.tapwinding)] := PtrInt(@obj.TapWinding);
    PropertyFlags[ord(TProp.tapwinding)] := [TPropertyFlag.DynamicDefault, TPropertyFlag.NonNegative, TPropertyFlag.NonZero];

    // string properties
    PropertyType[ord(TProp.bus)] := TPropertyType.StringProperty;
    PropertyOffset[ord(TProp.bus)] := PtrInt(@obj.RegulatedBus);

    // double properties (default type)
    PropertyOffset[ord(TProp.vreg)] := PtrInt(@obj.Vreg);
    PropertyFlags[ord(TProp.vreg)] := [TPropertyFlag.Units_V];

    PropertyOffset[ord(TProp.band)] := PtrInt(@obj.Bandwidth);
    PropertyOffset[ord(TProp.ptratio)] := PtrInt(@obj.PTRatio);

    PropertyOffset[ord(TProp.ctprim)] := PtrInt(@obj.CTRating);
    PropertyFlags[ord(TProp.ctprim)] := [TPropertyFlag.Units_A];

    PropertyOffset[ord(TProp.R)] := PtrInt(@obj.R);
    PropertyOffset[ord(TProp.X)] := PtrInt(@obj.X);

    PropertyOffset[ord(TProp.delay)] := PtrInt(@obj.TimeDelay);
    PropertyFlags[ord(TProp.delay)] := [TPropertyFlag.Units_s, TPropertyFlag.NonNegative];

    PropertyOffset[ord(TProp.revvreg)] := PtrInt(@obj.revVreg);
    PropertyOffset[ord(TProp.revband)] := PtrInt(@obj.revBandwidth);
    PropertyOffset[ord(TProp.revR)] := PtrInt(@obj.revR);
    PropertyOffset[ord(TProp.revX)] := PtrInt(@obj.revX);

    PropertyOffset[ord(TProp.tapdelay)] := PtrInt(@obj.TapDelay);
    PropertyFlags[ord(TProp.tapdelay)] := [TPropertyFlag.Units_s, TPropertyFlag.NonNegative];

    PropertyOffset[ord(TProp.RemotePTRatio)] := PtrInt(@obj.RemotePTRatio);
    PropertyFlags[ord(TProp.RemotePTRatio)] := [TPropertyFlag.DynamicDefault];

    PropertyOffset[ord(TProp.LDC_Z)] := PtrInt(@obj.LDC_Z);
    PropertyOffset[ord(TProp.rev_Z)] := PtrInt(@obj.revLDC_Z);

    PropertyOffset[ord(TProp.RevThreshold)] := PtrInt(@obj.RevPowerThreshold);
    PropertyFlags[ord(TProp.RevThreshold)] := [TPropertyFlag.Units_kW];
    PropertyScale[ord(TProp.RevThreshold)] := 1000;

    PropertyOffset[ord(TProp.FwdThreshold)] := PtrInt(@obj.FwdPowerThreshold);
    PropertyFlags[ord(TProp.FwdThreshold)] := [TPropertyFlag.Units_kW];
    PropertyScale[ord(TProp.FwdThreshold)] := 1000;

    PropertyOffset[ord(TProp.revDelay)] := PtrInt(@obj.RevDelay);
    PropertyFlags[ord(TProp.revdelay)] := [TPropertyFlag.Units_s, TPropertyFlag.NonNegative];

    PropertyOffset[ord(TProp.Vlimit)] := PtrInt(@obj.Vlimit);
    PropertyFlags[ord(TProp.Vlimit)] := [TPropertyFlag.Units_V];

    // boolean action
    PropertyType[ord(TProp.Reset)] := TPropertyType.BooleanActionProperty;
    PropertyOffset[ord(TProp.Reset)] := PtrInt(@DoReset);

    ActiveProperty := NumPropsThisClass;
    inherited DefineProperties();
end;

function TRegControl.NewObject(const ObjName: String; Activate: Boolean): Pointer;
var
    obj: TObj;
begin
    obj := TObj.Create(Self, ObjName);
    if Activate then 
        ActiveCircuit.SetActiveCktElement(obj);
    obj.ClassIndex := AddObjectToList(obj, Activate);
    Result := obj;
end;

function TRegControl.EndEdit(ptr: Pointer; const NumChanges: integer): Boolean;
var
    obj: TObj;
    firstPropEdit: Integer;
begin
    obj := TObj(ptr);
    firstPropEdit := obj.PrpSequence[NumProperties + 1] + 1;
    if (obj.PrpSequence[ord(TProp.RevThreshold)] >= firstPropEdit) and (obj.PrpSequence[ord(TProp.FwdThreshold)] < firstPropEdit) then
    begin
        // RevThreshold was modified in this edit operation, but not FwdThreshold; follow the compatibility,
        // setting a band around 0.
        // "abs" added to ensure correct behavior (RevPowerThreshold < FwdPowerThreshold).
        obj.FwdPowerThreshold := abs(obj.RevPowerThreshold);
        obj.RevPowerThreshold := -obj.FwdPowerThreshold;
        // Note: this is done like this `if` block to mirror the behavior from EPRI's code, but we could
        // just check if the property was set globally (instead of just this edit context).
    end;
    obj.RecalcElementData();
    Exclude(obj.Flags, Flg.EditingActive);
    Result := True;
end;

procedure TRegControlObj.PropertySideEffects(Idx: Integer; previousIntVal: Integer; setterFlags: TDSSPropertySetterFlags);
begin
    case Idx of
        ord(TProp.Transformer):
        begin
            SetMonitoredElement(controlledElement);  // same for this controller            
            PrpSequence[Idx] := -10; // make sure Transformer prop is first
        end;
        ord(TProp.winding):
        begin
            Tapwinding := ElementTerminal;  // Resets if property re-assigned
            // SetAsNextSeq(ord(TProp.tapwinding)); -- not really required
        end;
        ord(TProp.ptratio):
            RemotePTRatio := PTRatio;  // re-initialise RemotePTRatio whenever PTRatio is set
        ord(TProp.debugtrace):
            if DebugTrace then
            begin
                FreeAndNil(TraceFile);
                TraceFile := TBufferedFileStream.Create(DSS.OutputDirectory + 'REG_' + Name + '.csv', fmCreate);
                FSWriteln(TraceFile, 'Hour, Sec, ControlIteration, Iterations, LoadMultiplier, Present Tap, Pending Change, Actual Change, Increment, Min Tap, Max Tap');
                FSFlush(Tracefile);
            end
            else
            begin
                FreeAndNil(TraceFile);
            end;
        ord(TProp.maxtapchange):
            TapLimitPerChange := max(0, TapLimitPerChange);
    end;
    inherited PropertySideEffects(Idx, previousIntVal, setterFlags);
end;

procedure TRegControlObj.MakeLike(OtherPtr: Pointer);
var
    Other: TObj;
begin
    inherited MakeLike(OtherPtr);
    Other := TObj(OtherPtr);
    FNphases := Other.Fnphases;
    SetNConds(Other.FNConds); // Force Reallocation of terminal stuff

    SetControlledElement(Other.controlledElement);  // Pointer to target circuit element
    ElementTerminal := Other.ElementTerminal;

    Vreg := Other.Vreg;
    Bandwidth := Other.Bandwidth;
    PTRatio := Other.PTRatio;
    RemotePTRatio := Other.RemotePTRatio;
    CTRating := Other.CTRating;
    R := Other.R;
    X := Other.X;
    RegulatedBus := Other.RegulatedBus;
    TimeDelay := Other.TimeDelay;
    IsReversible := Other.IsReversible;
    revVreg := Other.revVreg;
    revBandwidth := Other.revBandwidth;
    revR := Other.revR;
    revX := Other.revX;
    TapDelay := Other.TapDelay;
    TapWinding := Other.TapWinding;
    Inversetime := Other.Inversetime;

    TapLimitPerChange := Other.TapLimitPerChange;
    RevPowerThreshold := Other.RevPowerThreshold;
    FwdPowerThreshold := Other.FwdPowerThreshold;
    RevDelay := Other.RevDelay;
    ReverseNeutral := Other.ReverseNeutral;
    ShowEventLog := Other.ShowEventLog;
    // DebugTrace := Other.DebugTrace;  Always default to NO

    FPTphase := Other.FPTphase;
    SetTapNum(Other.TapNum());
    CogenEnabled := Other.CogenEnabled;
    IdleEnabled := Other.IdleEnabled;
    IdleReverseEnabled := Other.IdleReverseEnabled;
    IdleForwardEnabled := Other.IdleForwardEnabled;

    LDC_Z := Other.LDC_Z;
    RevLDC_Z := Other.revLDC_Z;
end;

constructor TRegControlObj.Create(ParClass: TDSSClass; const RegControlName: String);
begin
    inherited Create(ParClass, RegControlName);
    DSSObjType := ParClass.DSSClassType;
    TraceFile := nil;

    LastChange := 0;

    FNPhases := 3;  // Directly set conds and phases
    FNConds := 3;
    SetNTerms(1);  // this forces allocation of terminals and conductors in base class

    Vreg := 120.0;
    Bandwidth := 3.0;
    PTRatio := 60.0;
    RemotePTRatio := PTRatio;
    CTRating := 300.0;
    R := 0.0;
    X := 0.0;
    LDC_Z := 0.0;
    TimeDelay := 15.0;

    FPTphase := 1;

    LDCActive := FALSE;
    TapDelay := 2.0;
    TapLimitPerChange := 16;

    DebugTrace := FALSE;
    Armed := FALSE;

    // Reverse mode variables
    revVreg := 120.0;
    revBandwidth := 3.0;
    revR := 0.0;
    revX := 0.0;
    revLDC_Z := 0.0;
    revDelay := 60.0; // Power must be reversed this long before it will reverse
    RevPowerThreshold := -100000.0; // -100 kW
    FwdPowerThreshold := 100000.0; // 100 kW
    IsReversible := FALSE;
    ReversePending := FALSE;
    InReverseMode := FALSE;
    ReverseNeutral := FALSE;
    InCogenMode := FALSE;
    CogenEnabled := FALSE;
    IdleEnabled := FALSE;
    IdleReverseEnabled := FALSE;
    IdleForwardEnabled := FALSE;

    RevHandle := 0;
    RevBackHandle := 0;

    SetControlledElement(NIL);
    ElementTerminal := 1;
    TapWinding := ElementTerminal;

    VBuffer := NIL;
    CBuffer := NIL;

    DSSObjType := ParClass.DSSClassType; //REG_CONTROL;

    Inversetime := FALSE;
    RegulatedBus := '';
    Vlimit := 0.0;

    ControlActionHandle := 0;

   //  RecalcElementData();
end;

destructor TRegControlObj.Destroy;
begin
    if Assigned(VBuffer) then
        ReallocMem(VBuffer, 0);
    if Assigned(CBuffer) then
        ReallocMem(CBuffer, 0);

    FreeAndNil(TraceFile);

    inherited Destroy;
end;

procedure TRegControlObj.RecalcElementData();
var
    ename: String;
begin
    if (R <> 0.0) or (X <> 0.0) or (LDC_Z > 0.0) then
        LDCActive := TRUE
    else
        LDCActive := FALSE;
    if Length(RegulatedBus) = 0 then
        UsingRegulatedBus := FALSE
    else
        UsingRegulatedBus := TRUE;

    if controlledElement = NIL then
    begin
        // element not found or not set
        DoErrorMsg(
            Format(_('RegControl: "%s"'), [Self.Name]),
            _('Transformer Element is not set.'),
            _('Element must be defined previously.'), 124);
        Exit;
    end;

    if UsingRegulatedBus then
    begin
        FNphases := 1;     // Only need one phase
        SetNConds(2);
    end
    else
    begin
        FNphases := controlledElement.NPhases;
        SetNConds(FNphases);
        if FPTphase > FNphases then
        begin
            FPTphase := 1;
            SetAsNextSeq(ord(TProp.PTphase));
        end;
    end;

    if (Comparetext(controlledElement.DSSClassName, 'transformer') = 0) or  // either should work
        (Comparetext(controlledElement.DSSClassName, 'autotrans') = 0) then
    begin
        if ElementTerminal > controlledElement.NTerms() then
        begin
            DoErrorMsg(
                Format(_('RegControl: "%s"'), [Name]),
                Format(_('Winding no. "%d" does not exist.'), [ElementTerminal]),
                _('Respecify Monitored Winding no.'), 122);
        end
        else
        begin
            // Sets name of i-th terminal's connected bus in RegControl's buslist
            // This value will be used to set the NodeRef array (see Sample function)
            if UsingRegulatedBus then
                Setbus(1, RegulatedBus)   // hopefully this will actually exist
            else
                Setbus(1, controlledElement.GetBus(ElementTerminal));
            ReAllocMem(VBuffer, SizeOf(Complex) * controlledElement.NPhases);  // buffer to hold regulator voltages
            ReAllocMem(CBuffer, SizeOf(Complex) * controlledElement.Yorder);
        end;
    end
    else
    begin
        ename := controlledElement.Name();
        SetControlledElement(NIL);
        DoErrorMsg(
            Format(_('RegControl: "%s"'), [Self.Name]),
            Format(_('Controlled Regulator Element "%s" is not a transformer.'), [ename]),
            _('Element must be defined previously.'), 123);
    end;
end;

function TRegControlObj.GetControlVoltage(VBuffer: pComplexArray; Nphs: Integer; PTRatio: Double): Complex;
var
    i: Integer;
    V: Double;
begin
    case FPTphase of
//         AVGPHASES: Begin
//                        Result := 0;
//                        FOR i := 1 to Nphs Do Result := Result + Cabs(VBuffer[i]);
//                        Result := Result / (Nphs*PTRatio);
//                    End;
//
        MAXPHASE:
        begin
            ControlledPhase := 1;
            V := Cabs(VBuffer[ControlledPhase]);
            for i := 2 to Nphs do
                if Cabs(VBuffer[i]) > V then
                begin
                    V := Cabs(VBuffer[i]);
                    ControlledPhase := i;
                end;
            Result := VBuffer[ControlledPhase] / PTRatio;
        end;
        MINPHASE:
        begin
            ControlledPhase := 1;
            V := Cabs(VBuffer[ControlledPhase]);
            for i := 2 to Nphs do
                if Cabs(VBuffer[i]) < V then
                begin
                    V := Cabs(VBuffer[i]);
                    ControlledPhase := i;
                end;
            Result := VBuffer[ControlledPhase] / PTRatio;
        end;
    else
    // Just use one phase because that's what most controls do.
        Result := VBuffer[FPTPhase] / PTRatio;
        ControlledPhase := FPTPhase;
    end;
end;

procedure TRegControlObj.DumpProperties(F: TStream; Complete: Boolean; Leaf: Boolean);
var
    i: Integer;
begin
    inherited DumpProperties(F, Complete);

    for i := 1 to ParentClass.NumProperties do
    begin
        FSWriteln(F, '~ ' + ParentClass.PropertyName[i] + '=' + PropertyValue(i));
    end;

    if Complete then
    begin
        FSWriteln(F, '! Bus =' + GetBus(1));
        FSWriteln(F);
    end;
end;

function TRegControlObj.AtLeastOneTap(const ProposedChange: Double; Increment: Double): Double;
// Called in STATIC mode
// Changes 70% of the way but at least one tap, subject to maximum allowable tap change
var
    nTaps: Integer;
begin
    nTaps := Trunc(0.7 * Abs(ProposedChange) / Increment);

    if nTaps = 0 then
        nTaps := 1;

    if nTaps > TapLimitPerChange then
        nTaps := TapLimitPerChange;

    LastChange := nTaps;

    if ProposedChange > 0.0    // check sign on change
    then
    begin
        Result := nTaps * Increment;
    end
    else
    begin
        Result := -nTaps * Increment;
        LastChange := -nTaps;
    end;
end;

function OneInDirectionOf(obj: TObj; var ProposedChange: Double; Increment: Double): Double;
// Computes the amount of one tap change in the direction of the pending tapchange
// Automatically decrements the proposed change by that amount
begin
    obj.LastChange := 0;
    if ProposedChange > 0.0 then
    begin
        Result := Increment;
        obj.LastChange := 1;
        ProposedChange := ProposedChange - Increment;
    end
    else
    begin
        Result := -Increment;
        obj.LastChange := -1;
        ProposedChange := ProposedChange + Increment;
    end;

    if Abs(ProposedChange) < 0.9 * Increment then
        ProposedChange := 0.0;
end;

procedure TRegControlObj.DoPendingAction(const Code, ProxyHdl: Integer);
// 2-23-00 Modified to change one tap at a time
var
    TapChangeToMake: Double;
    tr: TControlledTransformerObj;
    solution: TSolutionObj;
begin
    solution := ActiveCircuit.Solution;
    case Code of
        ACTION_TAPCHANGE:
        begin
            if (DebugTrace) then
                RegWriteDebugRecord(Format('+++ %.6g s: Handling TapChange = %.8g', [solution.DynaVars.t, PendingTapChange()]));

            if PendingTapChange() = 0.0 then  // Check to make sure control has not reset
                Armed := FALSE
            else
            begin
                tr := Transformer();
                // Transformer PresentTap property automatically limits tap
                case solution.ControlMode of
                    CTRLSTATIC:
                    begin
                        TapChangeToMake := AtLeastOneTap(PendingTapChange(), tr.TapIncrement(TapWinding));
                        if (DebugTrace) then
                            RegWriteTraceRecord(TapChangeToMake);
                        tr.SetPresentTap(TapWinding, tr.PresentTap(TapWinding) + TapChangeToMake);
                        if ShowEventLog then
                            AppendtoEventLog('Regulator.' + controlledElement.Name(), Format(' Changed %d taps to %-.6g.', [Lastchange, tr.PresentTap(TapWinding)]));
                        SetPendingTapChange(0.0);  // Reset to no change.  Program will determine if another needed.
                        Armed := FALSE;
                    end;

                    EVENTDRIVEN:
                    begin
                        TapChangeToMake := OneInDirectionOf(Self, FPendingTapChange, tr.TapIncrement(TapWinding));
                        if (DebugTrace) then
                            RegWriteTraceRecord(TapChangeToMake);
                        tr.SetPresentTap(TapWinding, tr.PresentTap(TapWinding) + TapChangeToMake);
                        if ShowEventLog then 
                            AppendtoEventLog('Regulator.' + controlledElement.Name(), Format(' Changed %d tap to %-.6g.',[Lastchange, tr.PresentTap(TapWinding)]));
                        if DebugTrace then
                            RegWriteDebugRecord(Format('--- Regulator.%s Changed %d tap to %-.6g.', [controlledElement.Name(), Lastchange, tr.PresentTap(TapWinding)]));

                        if PendingTapChange() <> 0.0 then
                            ActiveCircuit.ControlQueue.Push(TapDelay, 0, 0, Self)
                        else
                            Armed := FALSE;
                    end;

                    TIMEDRIVEN:
                    begin
                        TapChangeToMake := OneInDirectionOf(Self, FPendingTapChange, tr.TapIncrement(TapWinding));
                        if (DebugTrace) then
                            RegWriteTraceRecord(TapChangeToMake);
                        tr.SetPresentTap(TapWinding, tr.PresentTap(TapWinding) + TapChangeToMake);
                        if ShowEventLog then
                            AppendtoEventLog('Regulator.' + controlledElement.Name(), Format(' Changed %d tap to %-.6g.', [Lastchange, tr.PresentTap(TapWinding)]));
                        if (DebugTrace) then
                            RegWriteDebugRecord(Format('--- Regulator.%s Changed %d tap to %-.6g.', [controlledElement.Name(), Lastchange, tr.PresentTap(TapWinding)]));

                        if PendingTapChange() <> 0.0 then
                            ActiveCircuit.ControlQueue.Push(TapDelay, 0, 0, Self)
                        else
                            Armed := FALSE;
                    end;

                    MULTIRATE:
                    begin
                        TapChangeToMake := OneInDirectionOf(Self, FPendingTapChange, tr.TapIncrement(TapWinding));
                        if (DebugTrace) then
                            RegWriteTraceRecord(TapChangeToMake);
                        tr.SetPresentTap(TapWinding, tr.PresentTap(TapWinding) + TapChangeToMake);
                        if ShowEventLog then
                            AppendtoEventLog('Regulator.' + controlledElement.Name(), Format(' Changed %d tap to %-.6g.', [Lastchange, tr.PresentTap(TapWinding)]));
                        if (DebugTrace) then
                            RegWriteDebugRecord(Format('--- Regulator.%s Changed %d tap to %-.6g.', [controlledElement.Name(), Lastchange, tr.PresentTap(TapWinding)]));

                        if PendingTapChange() <> 0.0 then
                            ActiveCircuit.ControlQueue.Push(TapDelay, 0, 0, Self)
                        else
                            Armed := FALSE;
                    end;

                end;
            end;
        end;  // ACTION_TAPCHANGE

        ACTION_REVERSE:
        begin  // Toggle reverse mode or Cogen mode flag
            if (DebugTrace) then
                RegWriteDebugRecord(Format('%-.6g, Handling Reverse Action, ReversePending=%s, InReverseMode=%s',
                    [solution.dynavars.dblHour, BoolToStr(ReversePending, TRUE), BoolToStr(InReverseMode, TRUE)]));
            if ReversePending then        // check to see if action has reset
            begin
                if CogenEnabled then
                begin   // Cogen mode takes precedence if present
                    if InCogenMode then
                        InCogenMode := FALSE
                    else
                        InCogenMode := TRUE;
                end
                else
                if InReverseMode then
                    InReverseMode := FALSE
                else
                    InReverseMode := TRUE;
                ReversePending := FALSE;
            end;
        end;  // ACTION_REVERSE

    end;
end;

procedure TRegControlObj.Sample();
// This is where it all happens ...
var
    BoostNeeded,
    Increment,
    Vactual,
    VregTest,
    BandTest,
    Vboost: Double;
    VlocalBus: Double;
    FwdPower: Double;
    Vcontrol,
    VLDC,
    ILDC: Complex;
    TapChangeIsNeeded: Boolean;
    LookingForward: Boolean;
    i, ii: Integer;
    ControlledTransformer: TControlledTransformerObj;
    TransformerConnection: Integer;
begin
    ControlledTransformer := Transformer();

    if TapLimitPerChange = 0 then
    begin
        SetPendingTapChange(0);
        Exit;
    end;

    LookingForward := (not InReverseMode) or InCogenMode; // Always looking forward in cogen mode

     // First, check the direction of power flow to see if we need to reverse direction
     // Don't do this if using regulated bus logic
    if not UsingRegulatedBus then
    begin
        if (DebugTrace) then 
            RegWriteDebugRecord(Format(
                '%-.6g, 2-Looking forward= %s *** Incogenmode=%s',
                [ActiveCircuit.Solution.DynaVars.dblHour, BoolToStr(LookingForward, TRUE), BoolToStr(InCogenMode, TRUE)]
            ));
    
        if IsReversible or CogenEnabled then
        begin
            if LookingForward and (not InCogenMode) then   // If looking forward, check to see if we should reverse
            begin
                FwdPower := -ControlledTransformer.Power(ElementTerminal).re;  // watts
                if (not ReversePending) then  // If reverse is already pending, don't send any more messages
                begin
                    if (FwdPower < RevPowerThreshold) then
                    begin
                        ReversePending := TRUE;
                        RevHandle := ActiveCircuit.ControlQueue.Push(RevDelay, ACTION_REVERSE, 0, Self);
                        if (DebugTrace) then
                            RegWriteDebugRecord(Format('%-.6g, 1- Pushed Reverse Action, Handle=%d, FwdPower=%.8g', 
                                [ActiveCircuit.Solution.DynaVars.dblHour, RevHandle, FwdPower]
                            ));
                    end
                end;
                if ReversePending and (FwdPower >= RevPowerThreshold) then // Reset  reverse pending
                begin
                    ReversePending := FALSE; // Reset it if power goes back
                    if RevHandle > 0 then
                    begin
                        if (DebugTrace) then
                            RegWriteDebugRecord(Format('Deleting Reverse Action, Handle=%d', [RevHandle]));
                        ActiveCircuit.ControlQueue.Delete(RevHandle);
                        RevHandle := 0;   // reset for next time
                    end;
                end;
            end

            else      // Looking the reverse direction or in cogen mode

            begin   // If reversed look to see if power is back in forward direction
                if (DebugTrace) then 
                    RegWriteDebugRecord(Format(
                        '%-.6g, 3-Looking Forward=%s *** Incogenmode=%s',
                        [ActiveCircuit.Solution.DynaVars.dblHour, BoolToStr(Lookingforward, TRUE), BoolToStr(InCogenMode, TRUE)]
                    ));

                FwdPower := -ControlledTransformer.Power(ElementTerminal).re;  // watts
                if not ReversePending then
                begin
                    if (FwdPower > FwdPowerThreshold) then
                    begin
                        ReversePending := TRUE;
                        RevBackHandle := ActiveCircuit.ControlQueue.Push(RevDelay, ACTION_REVERSE, 0, Self);
                        if (DebugTrace) then
                            RegWriteDebugRecord(Format('Pushed ReverseBack Action to switch back, Handle=%d, FwdPower=%.8g', [RevBackHandle, FwdPower]));
                    end
                end;
                if ReversePending and (FwdPower <= FwdPowerThreshold) then // Reset  reverse pending                            Else
                begin
                    ReversePending := FALSE; // Reset it if power goes back
                    if RevBackHandle > 0 then
                    begin
                        if (DebugTrace) then
                            RegWriteDebugRecord(Format('Deleting ReverseBack Action, Handle=%d', [RevBackHandle]));
                        ActiveCircuit.ControlQueue.Delete(RevBackHandle);
                        RevBackHandle := 0;   // reset for next time
                    end;
                end;

                // Check for special case of Reverse Neutral where regulator is to move to neutral position
                // Both Cogen Mode and Reverse operation
                if ReverseNeutral then
                begin
                    if not Armed then
                    begin
                        SetPendingTapChange(0.0);
                        if (abs(ControlledTransformer.PresentTap(TapWinding) - 1.0) > Epsilon) then
                        begin
                            Increment := ControlledTransformer.TapIncrement(TapWinding);
                            SetPendingTapChange(Round((1.0 - ControlledTransformer.PresentTap(Tapwinding)) / Increment) * Increment);
                            if (PendingTapChange() <> 0.0) and not Armed then
                            begin
                                if (DebugTrace) then
                                    RegWriteDebugRecord(Format('*** %.6g s: Pushing TapChange = %.8g, delay= %.8g', [ActiveCircuit.Solution.DynaVars.t, PendingTapChange(), TapDelay]));
                                ActiveCircuit.ControlQueue.Push(TapDelay, ACTION_TAPCHANGE, 0, Self);
                                Armed := TRUE;
                            end;
                        end;
                    end;
                    Exit;  // We're done here in any case if Reverse neutral specified
                end;

            end; // Else
        end;
    end;


    if UsingRegulatedBus then
    begin
        TransformerConnection := ControlledTransformer.WdgConnection(ElementTerminal);
        ComputeVTerminal();   // Computes the voltage at the bus being regulated
        for i := 1 to Fnphases do
        begin
            case TransformerConnection of
                0:
                begin      // Wye
                    VBuffer[i] := Vterminal[i];
                end;
                1:
                begin   // Delta
                    ii := ControlledTransformer.RotatePhases(i);      // Get next phase in sequence using Transformer Obj rotate
                    VBuffer[i] := Vterminal[i] - Vterminal[ii];
                end;
                2:
                    raise Exception.Create(Format(_('%s: Series connection used in "%s" has not been implemented or tested!'), [FullName(), ControlledTransformer.FullName()]));
            end;
        end;
        Vcontrol := GetControlVoltage(VBuffer, Fnphases, RemotePTRatio);
    end
    else
    begin
        ControlledTransformer.GetWindingVoltages(ElementTerminal, VBuffer);
        Vcontrol := GetControlVoltage(VBuffer, Fnphases, PTRatio);
    end;

     // Check Vlimit
    if VlimitActive() then
    begin
        if UsingRegulatedBus then
        begin
            ControlledTransformer.GetWindingVoltages(ElementTerminal, VBuffer);
            Vlocalbus := Cabs(VBuffer[1] / PTRatio);
        end
        else
        begin
            Vlocalbus := Cabs(Vcontrol);
        end;
    end
    else
        Vlocalbus := 0.0; // to get rid of warning message;

     // Check for LDC
    if not UsingRegulatedBus and LDCActive then
    begin
        controlledElement.GetCurrents(Cbuffer);
        // Convert current to control current by CTRating
        ILDC := (CBuffer[controlledElement.NConds() * (ElementTerminal - 1) + ControlledPhase]) / CTRating;
        if LDC_Z = 0.0 then  // Standard R, X LDC
        begin
            if InReverseMode or InCogenMode then
                VLDC := Cmplx(revR, revX) * ILDC
            else
                VLDC := Cmplx(R, X) *  ILDC;
            Vcontrol := Vcontrol + VLDC;   // Direction on ILDC is INTO terminal, so this is equivalent to Vterm - (R+jX)*ILDC
        end
        else // Beckwith LDC_Z control mode
        begin
            if InReverseMode or InCogenMode then
                Vcontrol := Cmplx((Cabs(VControl) - Cabs(ILDC) * revLDC_Z), 0.0)
            else
                Vcontrol := Cmplx((Cabs(VControl) - Cabs(ILDC) * LDC_Z), 0.0);   // Just magnitudes
        end;
    end;

    Vactual := Cabs(Vcontrol);   // Assumes looking forward; see below

    // Check for out of band voltage
    if InReverseMode then
    begin
        Vactual := Vactual / ControlledTransformer.PresentTap(TapWinding);
        VregTest := RevVreg;
        BandTest := RevBandwidth;
    end
    else
    begin   // Forward or Cogen Modes
        if inCogenMode then
        begin
            VregTest := RevVreg;    // corrected Feb 25, 2021 for Huijuan Li
            BandTest := RevBandwidth;
        end
        else
        begin
            VregTest := Vreg;
            BandTest := Bandwidth;
        end;        
    end;
    if (Abs(VregTest - Vactual) > BandTest / 2.0) then
        TapChangeIsNeeded := TRUE
    else
        TapChangeIsNeeded := FALSE;

    if TapChangeIsNeeded and IdleEnabled and (CogenEnabled or IsReversible) then
    begin
        FwdPower := -ControlledTransformer.Power(ElementTerminal).re; // W
        if (FwdPower >= RevPowerThreshold) or (FwdPower <= FwdPowerThreshold) then
        begin
            TapChangeIsNeeded := false; // idle in no-load zone
        end;
        if (not TapChangeIsNeeded) and DebugTrace then
        begin
            RegWriteDebugRecord(Format('Idling in No Load zone, FwdPower=%.8g', [FwdPower]));
        end;
    end;

    if TapChangeIsNeeded and IdleReverseEnabled and IsReversible and not ReverseNeutral then
    begin
        FwdPower := -ControlledTransformer.Power(ElementTerminal).re; // W
        if FwdPower < RevPowerThreshold then
        begin
            TapChangeIsNeeded := false; // idle in reverse zone
        end;
        if (not TapChangeIsNeeded) and DebugTrace then
        begin
            RegWriteDebugRecord(Format('Idling in reverse flow zone, FwdPower=%.8g', [FwdPower]));
        end;
    end;

    if TapChangeIsNeeded and IdleForwardEnabled and IsReversible then
    begin
        FwdPower := -ControlledTransformer.Power(ElementTerminal).re; // W
        if FwdPower > FwdPowerThreshold then
        begin
            TapChangeIsNeeded := false; // idle in forward zone
        end;
        if (not TapChangeIsNeeded) and DebugTrace then
        begin
            RegWriteDebugRecord(Format('Idling in forward flow zone, FwdPower=%.8g', [FwdPower]));
        end;
    end;

    if Vlimitactive() and (Vlocalbus > Vlimit) then
        TapChangeIsNeeded := TRUE;

    if not TapChangeIsNeeded then
    begin
        // Reset if back in band.
        SetPendingTapChange(0.0);
        if Armed then
        begin
            ActiveCircuit.ControlQueue.Delete(ControlActionHandle);
            Armed := FALSE;
            ControlActionHandle := 0;
        end;
        Exit;
    end;

    // Compute tapchange
    Vboost := (VregTest - Vactual);
    if Vlimitactive() and (Vlocalbus > Vlimit) then
        Vboost := (Vlimit - Vlocalbus);

    BoostNeeded := Vboost * PTRatio / ControlledTransformer.BaseVoltage(ElementTerminal);  // per unit Winding boost needed
    Increment := ControlledTransformer.TapIncrement(TapWinding);
    SetPendingTapChange(Round(BoostNeeded / Increment) * Increment);  // Make sure it is an even increment

    // If Tap is another winding or in REVERSE MODE, it has to move the other way to accomplish the change
    if (TapWinding <> ElementTerminal) or InReverseMode then
        SetPendingTapChange(-PendingTapChange());

    // Send Initial Tap Change message to control queue
    // Add Delay time to solution control queue

    if (PendingTapChange() = 0.0) or Armed then
        Exit;

    // Now see if any tap change is possible in desired direction  Else ignore
    if PendingTapChange() > 0.0 then
    begin
        if ControlledTransformer.PresentTap(TapWinding) < ControlledTransformer.MaxTap(TapWinding) then
        begin
            ControlActionHandle := ActiveCircuit.ControlQueue.Push(ComputeTimeDelay(Vactual), ACTION_TAPCHANGE, 0, Self);
            Armed := TRUE;  // Armed to change taps
        end;
    end
    else
    begin
        if ControlledTransformer.PresentTap(TapWinding) > ControlledTransformer.MinTap(TapWinding) then
        begin
            ControlActionHandle := ActiveCircuit.ControlQueue.Push(ComputeTimeDelay(Vactual), ACTION_TAPCHANGE, 0, Self);
            Armed := TRUE;  // Armed to change taps
        end;
    end;
end;

function TRegControlObj.Transformer(): TControlledTransformerObj;
begin
    Result := TControlledTransformerObj(ControlledElement);
end;

function TRegControlObj.TrWinding(): Integer;
begin
    Result := TapWinding;
end;

function TRegControlObj.TapNum(): Integer;
var
    tr: TControlledTransformerObj;
    ictrldWinding: Integer;
begin
    if controlledElement = NIL then
    begin
        Result := 0;
        Exit;
    end;
    tr := Transformer();
    ictrldWinding := TrWinding();
    Result := round((tr.PresentTap(ictrldWinding) - (tr.MaxTap(ictrldWinding) + tr.MinTap(ictrldWinding)) / 2.0) / tr.TapIncrement(ictrldWinding));
end;

function TRegControlObj.MinTap(): Double;
begin
    Result := Transformer().MinTap(TapWinding);
end;

function TRegControlObj.MaxTap(): Double;
begin
    Result := Transformer().MaxTap(TapWinding);
end;

function TRegControlObj.TapIncrement(): Double;
begin
    Result := Transformer().TapIncrement(TapWinding);
end;

function TRegControlObj.NumTaps(): Integer;
begin
    Result := Transformer().NumTaps(TapWinding);
end;

procedure TRegControlObj.RegWriteDebugRecord(S: String);
// write a general debug string
begin
    if DSS.InShowResults then
        Exit;
    try
        FSWriteln(TraceFile, S);
        FSFlush(TraceFile);
    except
        On E: Exception do
        begin
        end;
    end;
end;

procedure TRegControlObj.RegWriteTraceRecord(TapChangeMade: Double);
var
    Separator: String;
    sout: String;
    tr: TControlledTransformerObj;
begin
    if DSS.InShowResults then
        Exit;
    try
        Separator := ', ';
        tr := Transformer();
        WriteStr(sout,
            ActiveCircuit.Solution.DynaVars.intHour: 0, Separator,
            ActiveCircuit.Solution.DynaVars.t: 0: 3, Separator,
            ActiveCircuit.Solution.ControlIteration: 0, Separator,
            ActiveCircuit.Solution.Iteration: 0, Separator,
            ActiveCircuit.LoadMultiplier(): 6: 2, Separator,
            tr.PresentTap(ElementTerminal): 8: 5, Separator,
            PendingTapChange(): 8: 5, Separator,
            TapChangeMade: 8: 5, Separator,
            tr.TapIncrement(ElementTerminal): 8: 5, Separator,
            tr.MinTap(ElementTerminal): 8: 5, Separator,
            tr.MaxTap(ElementTerminal): 8: 5);

        FSWriteln(TraceFile, sout);
        FSFlush(TraceFile);
    except
        On E: Exception do
        begin // Do Nothing
        end;
    end;
end;

procedure TRegControlObj.Reset();
begin
    SetPendingTapChange(0.0);
    ARMED := FALSE;
end;

function TRegControlObj.PendingTapChange(): Double;
begin
    result := FPendingTapChange;
end;

procedure TRegControlObj.SetPendingTapChange(const Value: Double);
begin
    FPendingTapChange := Value;
    dblTraceParameter := Value;
end;

procedure TRegControlObj.SetTapNum(const Value: Integer);
var
    tr: TControlledTransformerObj;
    ictrldWinding: Integer;

begin
    if controlledElement = NIL then
        RecalcElementData();

    if controlledElement = NIL then
        Exit;

    tr := Transformer();
    ictrldWinding := TrWinding();
    tr.SetPresentTap(ictrldWinding, Value * tr.TapIncrement(ictrldWinding) + ((tr.MaxTap(ictrldWinding) + tr.MinTap(ictrldWinding)) / 2.0));

    // Tap range checking is done in PresentTap
    // You can attempt to set the tap at an illegal value but it won't do anything
end;


procedure TRegControlObj.MakePosSequence();
begin
    if controlledElement <> NIL then
    begin
        SetEnabled(controlledElement.Enabled());
        if UsingRegulatedBus then
            FNphases := 1
        else
            FNphases := controlledElement.NPhases;
        SetNConds(FNphases);
        if (Comparetext(controlledElement.DSSClassName, 'transformer') = 0) or   // either should work
            (Comparetext(controlledElement.DSSClassName, 'autotrans') = 0) then
        begin
        // Sets name of i-th terminal's connected bus in RegControl's buslist
        // This value will be used to set the NodeRef array (see Sample function)
            if UsingRegulatedBus then
                Setbus(1, RegulatedBus)   // hopefully this will actually exist
            else
                Setbus(1, controlledElement.GetBus(ElementTerminal));
            ReAllocMem(VBuffer, SizeOF(Complex) * controlledElement.NPhases);  // buffer to hold regulator voltages
            ReAllocMem(CBuffer, SizeOF(Complex) * controlledElement.Yorder);
        end;
    end;
    inherited;
end;

function TRegControlObj.ComputeTimeDelay(Vavg: Double): Double;
begin
    if inversetime then
        Result := TimeDelay / Min(10.0, (2.0 * Abs(Vreg - Vavg) / Bandwidth))
    else
        Result := TimeDelay;
end;

procedure TRegControlObj.SetEnabled(Value: WordBool);
begin
    // Do nothing else besides toggling the flag,
    // we don't need BusNameRedefined from CktElement.pas
    FEnabled := Value;
end;

function TRegControlObj.VLimitActive(): Boolean;
begin
    Result := VLimit > 0.0;
end;

finalization
    PhaseEnum.Free;
end.
