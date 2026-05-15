unit SwtControl_future;

// ----------------------------------------------------------
// Copyright (c) 2008-2016, Electric Power Research Institute, Inc.
// All rights reserved.
// ----------------------------------------------------------

interface

uses
    Classes,
    Command,
    ControlClass,
    ControlElem,
    BaseSwitch,
    CktElement,
    DSSClass,
    CAPI_Types,
    UComplex,
    DSSUcomplex;

type
{$SCOPEDENUMS ON}
    TSwtControlProp = (
        INVALID = 0,
        SwitchedObj = 1,
        SwitchedTerm = 2,
        Action = 3,
        Lock = 4, 
        Delay = 5,
        Normal = 6, 
        State = 7, 
        Reset = 8,
        RatedCurrent = 9
    );
    TSwtControlPropLegacy = TSwtControlProp;
{$SCOPEDENUMS OFF}

    TSwtControl_Future = class(TControlClass)
    PROTECTED
        procedure DefineProperties(); override;
    PUBLIC
        constructor Create(dssContext: TDSSContext);
        destructor Destroy; OVERRIDE;

        Function NewObject(const ObjName: String; Activate: Boolean = True): Pointer; OVERRIDE;
    end;

    TSwtControlObj = class(TBaseSwitchObj)
    PUBLIC
        constructor Create(ParClass: TDSSClass; const SwtControlName: String);
        destructor Destroy; OVERRIDE;
        procedure PropertySideEffects(Idx: Integer; previousIntVal: Integer; setterFlags: TDSSPropertySetterFlags); override;
        procedure MakeLike(OtherPtr: Pointer); override;

        procedure MakePosSequence(); OVERRIDE;  // Make a positive Sequence Model

        procedure RecalcElementData(); override;
        procedure Sample(); OVERRIDE;    // Sample control quantities and set action times in Control Queue
        procedure DoPendingAction(const Code, ProxyHdl: Integer); OVERRIDE;   // Do the action that is pending from last sample
        procedure Reset(); OVERRIDE;  // Reset to initial defined state
    end;

implementation

uses
    DSSClassDefs,
    DSSGlobals,
    Circuit,
    Sysutils,
    Utilities,
    solution,
    DSSHelper,
    DSSObjectHelper,
    TypInfo,
    Math;

type
    TObj = TSwtControlObj;
    TProp = TSwtControlProp;
    TPropLegacy = TSwtControlPropLegacy;
    TSwtControl = TSwtControl_Future;
const
    NumPropsThisClass = Ord(High(TProp));
var
    PropInfo: Pointer = NIL;
    PropInfoLegacy: Pointer = NIL;    
    ActionEnum, StateEnum: TDSSEnum;

constructor TSwtControl.Create(dssContext: TDSSContext);
begin
    if PropInfo = NIL then
    begin
        PropInfo := TypeInfo(TProp);
        PropInfoLegacy := TypeInfo(TPropLegacy);
        ActionEnum := TDSSEnum.Create('SwtControl: Action', False, 1, 1, 
            ['Close', 'Open'], 
            [ord(CTRL_CLOSE), ord(CTRL_OPEN)]);
        ActionEnum.DefaultValue := ord(CTRL_CLOSE);
        StateEnum := TDSSEnum.Create('SwtControl: State', False, 1, 1, 
            ['Closed', 'Open'], 
            [ord(CTRL_CLOSE), ord(CTRL_OPEN)]);
        StateEnum.DefaultValue := ord(CTRL_CLOSE);
    end;

    inherited Create(dssContext, SWT_CONTROL, 'SwtControl');
    sensitiveToFutureFeatures := True;
end;

destructor TSwtControl.Destroy;
begin
    inherited Destroy;
end;

procedure DoReset(obj: TObj);
begin
    // force a reset
    obj.Locked := FALSE;
    obj.Reset();
end;

function IsReadOnly(obj: TObj): Boolean;
begin
    Result := obj.Locked;
end;

procedure DoAction(obj: TObj; action: EControlAction);
var
    i: Integer;
begin
    if (action <> EControlAction.CTRL_OPEN) and (action <> EControlAction.CTRL_CLOSE) then
        Exit;

    for i := 1 to obj.stateNPhases do
    begin
        obj.PresentStates[i] := action;
    end;
    obj.SyncState();
end;

procedure TSwtControl.DefineProperties();
var 
    obj: TObj = NIL; // NIL (0) on purpose
begin
    Numproperties := NumPropsThisClass;
    CountPropertiesAndAllocate();
    PopulatePropertyNames(0, NumPropsThisClass, PropInfo, PropInfoLegacy);

    ObjectReadOnlyFunc := @IsReadOnly;

    // enum properties
    PropertyType[ord(TProp.Action)] := TPropertyType.StringEnumActionProperty;
    PropertyOffset[ord(TProp.Action)] := PtrInt(@DoAction);
    PropertyOffset2[ord(TProp.Action)] := PtrInt(ActionEnum);
    PropertyFlags[ord(TProp.Action)] := [TPropertyFlag.ConditionalReadOnly, TPropertyFlag.Deprecated, TPropertyFlag.Redundant];
    PropertyRedundantWith[ord(TProp.Action)] := ord(TProp.State);

    PropertyType[ord(TProp.Normal)] := TPropertyType.MappedStringEnumArrayProperty;
    PropertyOffset[ord(TProp.Normal)] := PtrInt(@obj.NormalStates);
    PropertyOffset2[ord(TProp.Normal)] := PtrInt(StateEnum);
    PropertyOffset3[ord(TProp.Normal)] := ptrint(@BaseSwitch.GetStateSize);
    PropertyFlags[ord(TProp.Normal)] := [TPropertyFlag.SizeIsFunction, TPropertyFlag.AllowBroadcastDSS, TPropertyFlag.AllowBroadcast];

    PropertyType[ord(TProp.State)] := TPropertyType.MappedStringEnumArrayProperty;
    PropertyOffset[ord(TProp.State)] := PtrInt(@obj.PresentStates);
    PropertyOffset2[ord(TProp.State)] := PtrInt(StateEnum);
    PropertyOffset3[ord(TProp.State)] := ptrint(@BaseSwitch.GetStateSize);
    PropertyFlags[ord(TProp.State)] := [TPropertyFlag.SizeIsFunction, TPropertyFlag.ConditionalReadOnly, TPropertyFlag.SyncState, TPropertyFlag.AllowBroadcastDSS, TPropertyFlag.AllowBroadcast];

    // boolean
    PropertyType[ord(TProp.Lock)] := TPropertyType.BooleanProperty;
    PropertyOffset[ord(TProp.Lock)] := PtrInt(@obj.Locked);

    // object references
    PropertyType[ord(TProp.SwitchedObj)] := TPropertyType.DSSObjectReferenceProperty;
    PropertyOffset[ord(TProp.SwitchedObj)] := PtrInt(@obj.controlledElement);
    PropertyOffset2[ord(TProp.SwitchedObj)] := 0;
    PropertyWriteFunction[ord(TProp.SwitchedObj)] := @SetObjControlledElement;
    PropertyFlags[ord(TProp.SwitchedObj)] := [TPropertyFlag.WriteByFunction]; //[TPropertyFlag.CheckForVar]; // not required for general cktelements

    // integer properties
    PropertyType[ord(TProp.SwitchedTerm)] := TPropertyType.IntegerProperty;
    PropertyOffset[ord(TProp.SwitchedTerm)] := PtrInt(@obj.ElementTerminal);
    PropertyFlags[ord(TProp.SwitchedTerm)] := [TPropertyFlag.NonNegative, TPropertyFlag.NonZero];

    // double properties (default type)
    PropertyOffset[ord(TProp.Delay)] := PtrInt(@obj.TimeDelay);
    PropertyFlags[ord(TProp.Delay)] := [TPropertyFlag.Units_s, TPropertyFlag.Unused, TPropertyFlag.Deprecated];

    PropertyOffset[ord(TProp.RatedCurrent)] := PtrInt(@obj.RatedCurrent);
    PropertyFlags[ord(TProp.RatedCurrent)] := [TPropertyFlag.Units_A];

    // boolean action
    PropertyType[ord(TProp.Reset)] := TPropertyType.BooleanActionProperty;
    PropertyOffset[ord(TProp.Reset)] := PtrInt(@DoReset);

    ActiveProperty := NumPropsThisClass;
    inherited DefineProperties();
end;

function TSwtControl.NewObject(const ObjName: String; Activate: Boolean): Pointer;
var
    obj: TObj;
begin
    obj := TObj.Create(Self, ObjName);
    if Activate then 
        ActiveCircuit.SetActiveCktElement(obj);
    obj.ClassIndex := AddObjectToList(obj, Activate);
    Result := obj;
end;

procedure TSwtControlObj.PropertySideEffects(Idx: Integer; previousIntVal: Integer; setterFlags: TDSSPropertySetterFlags);
var
    i: Integer;
begin
    case Idx of
        ord(TProp.SwitchedObj):
            SyncState(false);
        ord(TProp.Normal):
            NormalStateSet := true;
        ord(TProp.Action), ord(TProp.State):
        begin
            SyncState(false);
            if not NormalStateSet then
            begin
                for i := 1 to stateNPhases do
                begin
                    NormalStates[i] := PresentStates[i];
                end;
                NormalStateSet := true;
            end;
        end;
    end;
    inherited PropertySideEffects(Idx, previousIntVal, setterFlags);
end;

procedure TSwtControlObj.MakeLike(OtherPtr: Pointer);
var
    Other: TObj;
begin
    inherited MakeLike(OtherPtr);
    Other := TObj(OtherPtr);
    ElementTerminal := Other.ElementTerminal;
    SetControlledElement(Other.ControlledElement);  // Pointer to target circuit element
    TimeDelay := Other.TimeDelay;
    Locked := Other.Locked;
end;

constructor TSwtControlObj.Create(ParClass: TDSSClass; const SwtControlName: String);
begin
    inherited Create(ParClass, SwtControlName);
    DSSObjType := ParClass.DSSClassType;

    SetControlledElement(NIL);
    ElementTerminal := 1;

    // PresentStates/NormalStates/NormalStateSet/stateNPhases
    // are already initialized on parent class
   
    Locked := FALSE;
    TimeDelay := 120.0; // 2 minutes
end;

destructor TSwtControlObj.Destroy;
begin
    ReAllocMem(PresentStates, 0);
    ReAllocMem(NormalStates, 0);

    inherited Destroy;
end;

procedure TSwtControlObj.RecalcElementData();
begin
    if controlledElement = NIL then   // element not found
    begin
        DoErrorMsg(
            Format(_('SwtControl: "%s"'), [Self.Name]), 
            _('SwitchedObj is not set.'),
            _('Element must be defined previously.'), 387);
        Exit;
    end;

    FNphases := controlledElement.NPhases;
    SetNConds(FNphases);
    Setbus(1, controlledElement.GetBus(ElementTerminal));
    SyncState(false);
end;

procedure TSwtControlObj.MakePosSequence();
begin
    if controlledElement <> NIL then
    begin
        FNphases := controlledElement.NPhases;
        SetNConds(FNphases);
        Setbus(1, controlledElement.GetBus(ElementTerminal));
    end;
    inherited;
end;

procedure TSwtControlObj.DoPendingAction(const Code, ProxyHdl: Integer);
begin
end;

procedure TSwtControlObj.Sample();
begin
end;

procedure TSwtControlObj.Reset();
var
    i: Integer;
begin
    if Locked then
        Exit;

    for i := 1 to stateNPhases do
    begin
        PresentStates[i] := NormalStates[i];
    end;

    SyncState();
end;

finalization
    ActionEnum.Free;
    StateEnum.Free;
end.
