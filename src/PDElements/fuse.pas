unit Fuse;

// ----------------------------------------------------------
// Copyright (c) 2008-2015, Electric Power Research Institute, Inc.
// All rights reserved.
// ----------------------------------------------------------
//  A Fuse is a control element that is connected to a terminal of a
//  circuit element and controls the switches in the same or another terminal.
//
//  The control is usually placed in the
//  terminal of a line or transformer, but it could be any element
//
//  CktElement to be controlled must already exist.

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
    TFuseProp = (
        INVALID = 0,
        MonitoredObj = 1,
        MonitoredTerm = 2,
        SwitchedObj = 3,
        SwitchedTerm = 4,
        FuseCurve = 5,
        RatedCurrent = 6,
        Delay = 7,
        Action = 8,
        Normal = 9,
        State = 10,
        CurveMultiplier = 11,
        InterruptingRating = 12
    );
    TFusePropLegacy = TFuseProp;
{$SCOPEDENUMS OFF}

    TFuse = class(TControlClass)
    PRIVATE
        TCC_CurveClass: TDSSClass;
    PROTECTED
        procedure DefineProperties(); override;
    PUBLIC
        futureFeatures: Boolean;

        constructor Create(dssContext: TDSSContext);
        destructor Destroy; OVERRIDE;
        Function NewObject(const ObjName: String; Activate: Boolean = True): Pointer; OVERRIDE;
    end;

    TFuseObj = class(TBaseSwitchObj)
    PRIVATE
        hAction: ArrayOfInteger;  // handle to control queue actions
        ReadyToBlow: ArrayOfBoolean;
        CondOffset: Integer; // Offset for monitored terminal
        cBuffer: pComplexArray; // Complexarray buffer

    PUBLIC
        FuseCurve: TTCC_CurveObj;
        DelayTime: Double;
        CurveMultiplier: Double;
        InterruptingRating: Double;

        futureFeatures: Boolean;

        constructor Create(ParClass: TDSSClass; const FuseName: String);
        destructor Destroy; OVERRIDE;
        procedure PropertySideEffects(Idx: Integer; previousIntVal: Integer; setterFlags: TDSSPropertySetterFlags); override;
        procedure MakeLike(OtherPtr: Pointer); override;

        procedure RecalcElementData(); OVERRIDE;
        procedure CalcYPrim(); OVERRIDE;    // Always Zero for a Fuse

        procedure Sample(); OVERRIDE;    // Sample control quantities and set action times in Control Queue
        procedure DoPendingAction(const Phs, ProxyHdl: Integer); OVERRIDE;   // Do the action that is pending from last sample
        procedure Reset(); OVERRIDE;  // Reset to initial defined state

        procedure GetCurrents(Curr: pComplexArray); OVERRIDE; // Get present value of terminal Curr
        procedure SyncState(fromObjToCtrl: Boolean = false); override;
    end;

implementation

uses
    DSSClassDefs,
    DSSGlobals,
    Circuit,
    Sysutils,
    uCmatrix,
    MathUtil,
    DSSHelper,
    DSSObjectHelper,
    TypInfo;

type
    TObj = TFuseObj;
    TProp = TFuseProp;
    TPropLegacy = TFusePropLegacy;
const
    NumPropsThisClass = Ord(TProp.State);
    NumPropsThisClassFuture = Ord(High(TProp));
var
    PropInfo: Pointer = NIL;
    PropInfoLegacy: Pointer = NIL;    
    ActionEnum, StateEnum: TDSSEnum;

constructor TFuse.Create(dssContext: TDSSContext);
begin
    if PropInfo = NIL then
    begin
        PropInfo := TypeInfo(TProp);
        PropInfoLegacy := TypeInfo(TPropLegacy);
        ActionEnum := TDSSEnum.Create('Fuse: Action', False, 1, 1, 
            ['Close', 'Open'], [ord(CTRL_CLOSE), ord(CTRL_OPEN)]);
        StateEnum := TDSSEnum.Create('Fuse: State', False, 1, 1, 
            ['Closed', 'Open'], [ord(CTRL_CLOSE), ord(CTRL_OPEN)]);
    end;

    futureFeatures := (DSS_EXTENSIONS_COMPAT and ord(DSSCompatFlag.FutureFeatures)) <> 0;
    TCC_CurveClass := GetDSSClassPtr(dssContext, 'TCC_Curve');

    inherited Create(dssContext, FUSE_CONTROL, 'Fuse');
    sensitiveToFutureFeatures := True;
end;

destructor TFuse.Destroy;
begin
    inherited Destroy;
end;

procedure DoAction(obj: TObj; action: EControlAction);
var
    i: Integer;
begin
    case action of 
        CTRL_OPEN:
            for i := 1 to obj.FNPhases do
                obj.PresentStates[i] := CTRL_OPEN;
        CTRL_CLOSE:
            for i := 1 to obj.FNPhases do
                obj.PresentStates[i] := CTRL_CLOSE;
    end;
    obj.PropertySideEffects(ord(TProp.State), 0, []);
end;

function GetFuseStateSize(obj: TObj): Integer;
begin
    Result := obj.FNPhases;
    if obj.controlledElement <> NIL then
        Result := obj.controlledElement.NPhases;
end;

procedure TFuse.DefineProperties();
var 
    obj: TObj = NIL; // NIL (0) on purpose
    localNumProperties: Integer;
begin
    if not futureFeatures then
        NumProperties := NumPropsThisClass
    else
        NumProperties := NumPropsThisClassFuture;

    localNumProperties := NumProperties;

    CountPropertiesAndAllocate();
    PopulatePropertyNames(0, localNumProperties, PropInfo, PropInfoLegacy);

    // object properties
    PropertyType[ord(TProp.FuseCurve)] := TPropertyType.DSSObjectReferenceProperty;
    PropertyOffset[ord(TProp.FuseCurve)] := PtrInt(@obj.FuseCurve);
    PropertyOffset2[ord(TProp.FuseCurve)] := PtrInt(TCC_CurveClass);
    PropertyFlags[ord(TProp.FuseCurve)] := [TPropertyFlag.AllowNone];

    PropertyType[ord(TProp.MonitoredObj)] := TPropertyType.DSSObjectReferenceProperty;
    PropertyOffset[ord(TProp.MonitoredObj)] := PtrInt(@obj.MonitoredElement);
    //PropertyWriteFunction[ord(TProp.MonitoredObj)] := @SetObjMonitoredElement;
    PropertyFlags[ord(TProp.MonitoredObj)] := [TPropertyFlag.Required];//TPropertyFlag.WriteByFunction];//[TPropertyFlag.CheckForVar]; // not required for general cktelements

    PropertyType[ord(TProp.SwitchedObj)] := TPropertyType.DSSObjectReferenceProperty;
    PropertyOffset[ord(TProp.SwitchedObj)] := PtrInt(@obj.controlledElement);
    PropertyWriteFunction[ord(TProp.SwitchedObj)] := @SetObjControlledElement;
    PropertyFlags[ord(TProp.SwitchedObj)] := [TPropertyFlag.WriteByFunction];// [TPropertyFlag.CheckForVar]; // not required for general cktelements

    // integer properties
    PropertyType[ord(TProp.MonitoredTerm)] := TPropertyType.IntegerProperty;
    PropertyOffset[ord(TProp.MonitoredTerm)] := PtrInt(@obj.MonitoredElementTerminal);
    PropertyFlags[ord(TProp.MonitoredTerm)] := [TPropertyFlag.NonNegative, TPropertyFlag.NonZero];

    PropertyType[ord(TProp.SwitchedTerm)] := TPropertyType.IntegerProperty;
    PropertyOffset[ord(TProp.SwitchedTerm)] := PtrInt(@obj.ElementTerminal);
    PropertyFlags[ord(TProp.SwitchedTerm)] := [TPropertyFlag.NonNegative, TPropertyFlag.NonZero];

    // double properties
    PropertyOffset[ord(TProp.RatedCurrent)] := PtrInt(@obj.RatedCurrent);
    PropertyFlags[ord(TProp.RatedCurrent)] := [TPropertyFlag.Units_A];

    PropertyOffset[ord(TProp.Delay)] := PtrInt(@obj.DelayTime);
    PropertyFlags[ord(TProp.Delay)] := [TPropertyFlag.Units_s, TPropertyFlag.NonNegative];

    if futureFeatures then
    begin
        PropertyFlags[ord(TProp.RatedCurrent)] := [TPropertyFlag.Unused, TPropertyFlag.Units_A];

        PropertyOffset[ord(TProp.CurveMultiplier)] := ptruint(@obj.CurveMultiplier);

        PropertyOffset[ord(TProp.InterruptingRating)] := ptruint(@obj.InterruptingRating);
        PropertyFlags[ord(TProp.InterruptingRating)] := [TPropertyFlag.Unused, TPropertyFlag.Units_A];
    end;

    // enum action
    PropertyType[ord(TProp.Action)] := TPropertyType.StringEnumActionProperty;
    PropertyOffset[ord(TProp.Action)] := PtrInt(@DoAction); 
    PropertyOffset2[ord(TProp.Action)] := PtrInt(ActionEnum);
    PropertyFlags[ord(TProp.Action)] := [TPropertyFlag.Deprecated];
    PropertyDeprecatedMessage[ord(TProp.Action)] := 'Use "State" property instead.';

    PropertyType[ord(TProp.Normal)] := TPropertyType.MappedStringEnumArrayProperty;
    PropertyOffset[ord(TProp.Normal)] := ptrint(@obj.NormalStates); 
    PropertyOffset2[ord(TProp.Normal)] := ptrint(StateEnum); 
    PropertyOffset3[ord(TProp.Normal)] := ptrint(@GetFuseStateSize);
    PropertyFlags[ord(TProp.Normal)] := [TPropertyFlag.SizeIsFunction, TPropertyFlag.DynamicDefault, TPropertyFlag.AllowBroadcast];

    PropertyType[ord(TProp.State)] := TPropertyType.MappedStringEnumArrayProperty;
    PropertyOffset[ord(TProp.State)] := ptrint(@obj.PresentStates);
    PropertyOffset2[ord(TProp.State)] := ptrint(StateEnum); 
    PropertyOffset3[ord(TProp.State)] := ptrint(@GetFuseStateSize);
    PropertyFlags[ord(TProp.State)] := [TPropertyFlag.SizeIsFunction, TPropertyFlag.AllowBroadcast];

    ActiveProperty := localNumProperties;

    inherited DefineProperties();
end;

function TFuse.NewObject(const ObjName: String; Activate: Boolean): Pointer;
var
    obj: TObj;
begin
    obj := TObj.Create(Self, ObjName);
    if Activate then 
        ActiveCircuit.SetActiveCktElement(obj);
    obj.ClassIndex := AddObjectToList(obj, Activate);
    Result := obj;
end;

procedure TFuseObj.PropertySideEffects(Idx: Integer; previousIntVal: Integer; setterFlags: TDSSPropertySetterFlags);
var
    i: Integer;
begin
    case Idx of
        // Default the controlled element to the monitored element
        ord(TProp.MonitoredObj):
        begin
            SetMonitoredElement(MonitoredElement);
            SetControlledElement(MonitoredElement);
        end;
        ord(TProp.MonitoredTerm):
            ElementTerminal := MonitoredElementTerminal;
        ord(TProp.Normal):
            NormalStateSet := TRUE;
        ord(TProp.State):
        begin
            if not NormalStateSet then 
            begin
                for i := 1 to FNPhases do 
                    NormalStates[i] := PresentStates[i];
                
                NormalStateSet := TRUE; // normal state will default to state only the 1st state is specified.
            end;
            SyncState();
        end;
    end;
    inherited PropertySideEffects(Idx, previousIntVal, setterFlags);
end;

procedure TFuseObj.MakeLike(OtherPtr: Pointer);
var
    Other: TObj;
    i: Integer;
begin
    inherited MakeLike(OtherPtr);

    Other := TObj(OtherPtr);
    FNPhases := Other.Fnphases;
    SetNConds(Other.FNConds); // Force Reallocation of terminal stuff

    ElementTerminal := Other.ElementTerminal;
    SetControlledElement(Other.controlledElement);  // Pointer to target circuit element

    SetMonitoredElement(Other.MonitoredElement);  // Pointer to target circuit element
    MonitoredElementTerminal := Other.MonitoredElementTerminal;  // Pointer to target circuit element

    FuseCurve := Other.FuseCurve;
    RatedCurrent := Other.RatedCurrent;

    for i := 1 to FNConds do 
    begin
        PresentStates[i] := Other.PresentStates[i];
        NormalStates[i] := Other.NormalStates[i];
    end;
    CondOffset := Other.CondOffset;
end;

constructor TFuseObj.Create(ParClass: TDSSClass; const FuseName: String);
var
    i: Integer;
begin
    inherited Create(ParClass, FuseName);
    futureFeatures := TFuse(ParClass).futureFeatures;

    if not futureFeatures then
        FuseCurve := TFuse(ParClass).TCC_CurveClass.Find('tlink')
    else
        FuseCurve := NIL;

    RatedCurrent := 1.0;
    CurveMultiplier := 1.0;
    InterruptingRating := 0.0;

    SetLength(ReadyToBlow, FNConds + 1);
    SetLength(hAction, FNConds + 1);
    for i := 1 to FNConds do 
    begin
        ReadyToBlow[i] := FALSE;
        hAction[i] := 0;
    End;
    NormalStateSet := FALSE;

    cBuffer := NIL; // Complex buffer

    DSSObjType := ParClass.DSSClassType; //cap_CONTROL;

   //  RecalcElementData();
end;

destructor TFuseObj.Destroy;
begin
    Reallocmem(cBuffer, 0);
    inherited Destroy;
end;

procedure TFuseObj.RecalcElementData();
var
    i: Integer;
begin
    if MonitoredElement <> NIL then
    begin
        FNphases := MonitoredElement.NPhases; // Force number of phases to be same
        // if Fnphases > FUSEMAXDIM then
        //     DoSimpleMsg('Warning: Fuse %s: Number of phases > Max fuse dimension.', [Self.Name], 404);
        if MonitoredElementTerminal > MonitoredElement.NTerms() then
        begin
            DoErrorMsg(Format(_('Fuse: "%s"'), [Name]),
                Format(_('Terminal no. "%d" does not exist.'), [MonitoredElementTerminal]),
                _('Re-specify terminal no.'), 404);
        end
        else
        begin
            // Sets name of i-th terminal's connected bus in Fuse's buslist
            Setbus(1, MonitoredElement.GetBus(MonitoredElementTerminal));
            // Allocate a buffer big enough to hold everything from the monitored element
            ReAllocMem(cBuffer, SizeOF(cbuffer[1]) * MonitoredElement.Yorder);
            CondOffset := (MonitoredElementTerminal - 1) * MonitoredElement.NConds(); // for speedy sampling
        end;
    end;

    // Check for existence of Controlled Element

    // If previously assigned, reset HasOCPDevice flag in case this is a move
    if (PreviousControlledElement <> NIL) then
    begin
        Exclude(PreviousControlledElement.Flags, Flg.HasOCPDevice);
        PreviousControlledElement := ControlledElement;
    end;

    if controlledElement = NIL then
    begin
        // element not found
        DoErrorMsg(Format(_('Fuse: "%s"'), [Self.Name]),
            _('CktElement for SwitchedObj is not set.'),
            _('Element must be defined previously.'), 405);
        Exit;
    end;
    
    // Both CktElement and monitored element must already exist
    controlledElement.SetActiveTerminalIdx(ElementTerminal);  // Make the 1 st terminal active

    if FEnabled then
        Include(controlledElement.Flags, Flg.HasOCPDevice);  // For Reliability calcs

    SetNConds(controlledElement.NConds());
    SetLength(ReadyToBlow, FNConds + 1);
    SetLength(hAction, FNConds + 1);

    // Open/Close State of controlled element based on state assigned to the control
    for i := 1 to FNConds do
        if PresentStates[i] = CTRL_OPEN then
            controlledElement.SetConductorClosed(i, FALSE)
        else
            controlledElement.SetConductorClosed(i, TRUE);

    for i := 1 to FNConds do
        hAction[i] := 0;
    for i := 1 to FNConds do
        ReadyToBlow[i] := FALSE;
end;

procedure TFuseObj.CalcYPrim();
begin
  // leave YPrims as nil and they will be ignored
  // Yprim is zeroed when created.  Leave it as is.
  //  IF YPrim=nil THEN YPrim := TcMatrix.CreateMatrix(Yorder);
end;

procedure TFuseObj.GetCurrents(Curr: pComplexArray);
var
    i: Integer;
begin
    for i := 1 to FNConds do
        Curr[i] := 0;
end;

procedure TFuseObj.DoPendingAction(const Phs, ProxyHdl: Integer);
// Do what we're instructed by the control queue
// Theoretically, there shouldn't be anything on the queue unless we have to do something

// Only legal action is to open one phase
begin
    if (controlledElement = NIL) or (Phs > FNConds) then
        Exit;

    controlledElement.SetActiveTerminalIdx(ElementTerminal);
    if PresentStates[Phs] <> CTRL_CLOSE then
        Exit;

    if not ReadyToBlow[Phs] then
        Exit;
    
    // ignore if we became disarmed in meantime
    controlledElement.SetConductorClosed(Phs, FALSE);   // Open all phases of active terminal
    AppendtoEventLog(Self.FullName(), 'Phase ' + IntToStr(Phs) + ' Blown');
    hAction[phs] := 0;
end;

procedure TFuseObj.Sample();
var
    i: Integer;
    Cmag: Double;
    TripTime: Double;
begin
    SyncState(true);
    MonitoredElement.GetCurrents(cBuffer);

    for i := 1 to FNConds do // TODO: MONITORED VS CONTROLLED -- Min(FUSEMAXDIM, MonitoredElement.Nphases) do
    begin
        if PresentStates[i] <> CTRL_CLOSE then
            continue;
        
        TripTime := -1.0;

        // Check Phase Trip, if any

        if FuseCurve <> NIL then
        begin
            Cmag := Cabs(cBuffer[i]);
            if not futureFeatures then
                TripTime := FuseCurve.GetTCCTime(Cmag / RatedCurrent)
            else
                TripTime := FuseCurve.GetTCCTime(Cmag / CurveMultiplier);
        end;

        if TripTime > 0.0 then
        begin
            if not ReadyToBlow[i] then
            begin
                // Then arm for an open operation
                hAction[i] := ActiveCircuit.ControlQueue.Push(TripTime + Delaytime, i, 0, Self);
                ReadyToBlow[i] := TRUE;
            end;
        end
        else
        begin
            if ReadyToBlow[i] then
            begin
                // Current has dropped below pickup and it hasn't blown yet
                ActiveCircuit.ControlQueue.Delete(hAction[i]);  // Delete the fuse blow action
                ReadyToBlow[i] := FALSE;
            end;
        end;
    end;
end;

procedure TFuseObj.Reset();
var
    i: Integer;
begin
    if controlledElement = NIL then
        Exit;

    controlledElement.SetActiveTerminalIdx(ElementTerminal);

    for i := 1 to FNConds do
    begin
        PresentStates[i] := NormalStates[i];  // reset to normal state
        ReadyToBlow[i] := FALSE;
        hAction[i] := 0;
    end;

    SyncState();
end;

procedure TFuseObj.SyncState(fromObjToCtrl: Boolean = false);
var
    i: Integer;
    prevNConds: Integer;
begin
    prevNConds := FNConds;

    inherited SyncState(fromObjToCtrl);

    if prevNConds = FNConds then
        Exit;

    // Resize our extra structures
    SetLength(ReadyToBlow, FNConds + 1);
    SetLength(hAction, FNConds + 1);

    if prevNConds > FNConds then
        Exit;

    for i := prevNConds + 1 to FNConds do
    begin
        ReadyToBlow[i] := FALSE;
        hAction[i] := 0;
    end;
end;


finalization
    ActionEnum.Free;
    StateEnum.Free;
end.
