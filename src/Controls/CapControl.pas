unit CapControl;

// ----------------------------------------------------------
// Copyright (c) 2008-2015, Electric Power Research Institute, Inc.
// All rights reserved.
// ----------------------------------------------------------

//  A CapControl is a control element that is connected to a terminal of another
//  circuit element and controls a capacitor.  The control is usually placed in the
//  terminal of a line or transformer, although a voltage control device could be placed
//  in the terminal of the capacitor it controls
//
//  A CapControl is defined by a New command:
//
//  New CapControl.Name=myname Element=devclass.name terminal=[ 1|2|...] Capacitor = name
//
//  Capacitor to be controlled must already exist.

interface

uses
    Classes,
    Command,
    ControlClass,
    ControlElem,
    CktElement,
    Bus,
    DSSClass,
    CAPI_Types,
    UComplex, DSSUcomplex,
    Capacitor,
    utilities,
    CapUserControl,
    LoadShape;

type
{$SCOPEDENUMS ON}
    TCapControlPropLegacy = (
        INVALID = 0,
        element = 1,
        terminal = 2,
        capacitor = 3,
        typ = 4,
        PTratio = 5,
        CTratio = 6,
        ONsetting = 7,
        OFFsetting = 8,
        Delay = 9,
        VoltOverride = 10,
        Vmax = 11,
        Vmin = 12,
        DelayOFF = 13,
        DeadTime = 14,
        CTPhase = 15,
        PTPhase = 16,
        VBus = 17,
        EventLog = 18,
        UserModel = 19,
        UserData = 20,
        pctMinkvar = 21,
        Reset = 22,
        ControlSignal
    );
    TCapControlProp = (
        INVALID = 0,
        Element = 1,
        Terminal = 2,
        Capacitor = 3,
        typ = 4,
        PTRatio = 5,
        CTRatio = 6,
        OnSetting = 7,
        OffSetting = 8,
        Delay = 9,
        VoltOverride = 10,
        VMax = 11,
        VMin = 12,
        DelayOff = 13,
        DeadTime = 14,
        CTPhase = 15,
        PTPhase = 16,
        VBus = 17,
        EventLog = 18,
        UserModel = 19,
        UserData = 20,
        pctMinkvar = 21,
        Reset = 22,
        ControlSignal
    );
{$SCOPEDENUMS OFF}

    ECapControlType = (
        CURRENTCONTROL,
        VOLTAGECONTROL,
        KVARCONTROL,
        TIMECONTROL,
        PFCONTROL,
        FOLLOWCONTROL,
        USERCONTROL
    );

    // Fixed record structure for Public CapControl variables
    TCapControlVars = {$IFNDEF DSS_CAPI_NO_PACKED_RECORDS}Packed{$ENDIF} Record
        FCTPhase,
        FPTPhase  :Integer;   // "ALL" is -1

        ON_Value,
        OFF_Value,
        PFON_Value,
        PFOFF_Value,
        CTRatio,
        PTRatio,
        ONDelay,
        OFFDelay,
        DeadTime,
        LastOpenTime: Double;

        Voverride: LongBool;
        VoverrideEvent: Boolean;
        VoverrideBusSpecified: Boolean;     // Added 8-11-11

        VOverrideBusIndex :Integer;

        Vmax: Double;
        Vmin: Double;
        FPendingChange: EControlAction;
        ShouldSwitch: Boolean;  // True: action is pending
        Armed: Boolean;  // Control is armed for switching unless reset
        PresentState: EControlAction;
        InitialState: EControlAction;

        SampleP: Complex;        // two 64-bit numbers, kW, kvar
        SampleV: Double;
        SampleCurr: Double;

        NumCapSteps: Integer;
        AvailableSteps: Integer;   // available steps in controlled capacitor
        LastStepInService: Integer;   // Change this to force an update of cap states

        VOverrideBusName: String;
        CapacitorName: String;
        ControlActionHandle: Integer;
        CondOffset: Integer; // Offset for monitored terminal
    end;

    TCapControl = class(TControlClass)
    PROTECTED
        procedure DefineProperties(); override;
    PUBLIC
        constructor Create(dssContext: TDSSContext);
        destructor Destroy; OVERRIDE;
        Function NewObject(const ObjName: String; Activate: Boolean = True): Pointer; OVERRIDE;
    end;

    TCapControlObj = class(TControlElem)
    PUBLIC
        procedure SetEnabled(Value: WordBool); OVERRIDE;
    PRIVATE
        ControlledCapacitor: TCapacitorObj;
        cBuffer: pComplexArray;    // Complexarray buffer

        IsUserModel: Boolean;
        UserModel: TCapUserControl;
        UserModelNameStr, UserModelEditStr: String;

        FpctMinkvar: Double;
        ctrlSignalShape: TLoadShapeObj;        

        procedure GetControlVoltage(var ControlVoltage: Double);
        procedure GetControlCurrent(var ControlCurrent: Double);
        procedure GetBusVoltages(pBus: TDSSBus; Buff: pComplexArray);
    PUBLIC
        ControlType: ECapControlType;
        ControlVars: TCapControlVars;

        constructor Create(ParClass: TDSSClass; const CapControlName: String);
        destructor Destroy; OVERRIDE;
        procedure PropertySideEffects(Idx: Integer; previousIntVal: Integer; setterFlags: TDSSPropertySetterFlags); override;
        procedure MakeLike(OtherPtr: Pointer); override;

        procedure MakePosSequence(); OVERRIDE;  // Make a positive Sequence Model
        procedure RecalcElementData(); OVERRIDE;

        procedure Sample(); OVERRIDE;    // Sample control quantities and set action times in Control Queue
        procedure DoPendingAction(const Code, ProxyHdl: Integer); OVERRIDE;   // Do the action that is pending from last sample
        procedure Reset(); OVERRIDE;  // Reset to initial defined state

        function PendingChange(): EControlAction;
        procedure SetPendingChange(const Value: EControlAction);
    end;

implementation

uses
    DSSClassDefs,
    DSSGlobals,
    Circuit,
    Sysutils,
    uCmatrix,
    MathUtil,
    Math,
    DSSHelper,
    DSSObjectHelper,
    TypInfo;

type 
    TObj = TCapControlObj;
    TProp = TCapControlProp;
    TPropLegacy = TCapControlPropLegacy;
const
    NumPropsThisClass = Ord(High(TProp));
    AVGPHASES = -1;
    MAXPHASE = -2;
    MINPHASE = -3;
var
    PropInfo: Pointer = NIL;
    PropInfoLegacy: Pointer = NIL;
    TypeEnum: TDSSEnum;

constructor TCapControl.Create(dssContext: TDSSContext);
begin
    if PropInfo = NIL then
    begin
        PropInfo := TypeInfo(TProp);
        PropInfoLegacy := TypeInfo(TPropLegacy);
        TypeEnum := TDSSEnum.Create('CapControl: Type', True, 1, 1, 
            ['Current', 'Voltage', 'kvar', 'Time', 'PowerFactor', 'Follow'
                //, 'UserControl'
            ], 
            [ord(CURRENTCONTROL), ord(VOLTAGECONTROL), ord(KVARCONTROL), ord(TIMECONTROL), ord(PFCONTROL), ord(FOLLOWCONTROL)
                // , ord(USERCONTROL)
            ]);
    end;
    inherited Create(dssContext, CAP_CONTROL, 'CapControl');
end;

destructor TCapControl.Destroy;
begin
    inherited Destroy;
end;

procedure DoReset(obj: TObj);
begin
    // force a reset
    obj.Reset();
    //PropertyValue(22) := 'n'; // so it gets reported properly
end;

procedure TCapControl.DefineProperties();
var 
    obj: TObj = NIL; // NIL (0) on purpose
begin
    NumProperties := NumPropsThisClass;
    CountPropertiesAndAllocate();
    PopulatePropertyNames(0, NumPropsThisClass, PropInfo, PropInfoLegacy, False);

    // object references
    PropertyType[ord(TProp.capacitor)] := TPropertyType.DSSObjectReferenceProperty;
    PropertyOffset[ord(TProp.capacitor)] := PtrInt(@obj.controlledElement);
    PropertyOffset2[ord(TProp.capacitor)] := PtrInt(DSS.CapacitorClass);
    PropertyWriteFunction[ord(TProp.capacitor)] := @SetObjControlledElement;
    PropertyFlags[ord(TProp.capacitor)] := [TPropertyFlag.WriteByFunction, TPropertyFlag.CheckForVar, TPropertyFlag.Required]; // will automatically substitute @var value

    PropertyType[ord(TProp.element)] := TPropertyType.DSSObjectReferenceProperty;
    PropertyOffset[ord(TProp.element)] := PtrInt(@obj.MonitoredElement);
    PropertyOffset2[ord(TProp.element)] := 0;
    PropertyWriteFunction[ord(TProp.element)] := @SetObjMonitoredElement; // TODO: move to side-effect instead?
    PropertyFlags[ord(TProp.element)] := [TPropertyFlag.WriteByFunction];// [TPropertyFlag.CheckForVar]; // not required for general cktelements

    PropertyType[ord(TProp.ControlSignal)] := TPropertyType.DSSObjectReferenceProperty;
    PropertyOffset[ord(TProp.ControlSignal)] := PtrInt(@obj.ctrlSignalShape);
    PropertyOffset2[ord(TProp.ControlSignal)] := PtrInt(DSS.LoadShapeClass);
    //PropertyFlags[ord(TProp.ControlSignal)] := [TPropertyFlag.CheckForVar];

    // enum properties
    PropertyType[ord(TProp.typ)] := TPropertyType.MappedStringEnumProperty;
    PropertyOffset[ord(TProp.typ)] := PtrInt(@obj.ControlType);
    PropertyOffset2[ord(TProp.typ)] := PtrInt(TypeEnum);

    PropertyType[ord(TProp.PTphase)] := TPropertyType.MappedStringEnumProperty;
    PropertyOffset[ord(TProp.PTphase)] := PtrInt(@obj.ControlVars.FPTPhase);
    PropertyOffset2[ord(TProp.PTphase)] := PtrInt(DSS.MonPhaseEnum);

    PropertyType[ord(TProp.CTPhase)] := TPropertyType.MappedStringEnumProperty;
    PropertyOffset[ord(TProp.CTPhase)] := PtrInt(@obj.ControlVars.FCTPhase);
    PropertyOffset2[ord(TProp.CTPhase)] := PtrInt(DSS.MonPhaseEnum);

    // string properties
    PropertyType[ord(TProp.VBus)] := TPropertyType.StringProperty;
    PropertyOffset[ord(TProp.VBus)] := PtrInt(@obj.ControlVars.VOverrideBusName);

    PropertyType[ord(TProp.UserModel)] := TPropertyType.StringProperty;
    PropertyOffset[ord(TProp.UserModel)] := PtrInt(@obj.UserModelNameStr);
    PropertyFlags[ord(TProp.UserModel)] := [TPropertyFlag.IsFilename];

    PropertyType[ord(TProp.UserData)] := TPropertyType.StringProperty;
    PropertyOffset[ord(TProp.UserData)] := PtrInt(@obj.UserModelEditStr);

    // boolean properties
    PropertyType[ord(TProp.VoltOverride)] := TPropertyType.BooleanProperty;
    PropertyType[ord(TProp.EventLog)] := TPropertyType.BooleanProperty;
    PropertyOffset[ord(TProp.VoltOverride)] := PtrInt(@obj.ControlVars.Voverride);
    PropertyOffset[ord(TProp.EventLog)] := PtrInt(@obj.ShowEventLog);

    // integer properties
    PropertyType[ord(TProp.terminal)] := TPropertyType.IntegerProperty;
    PropertyOffset[ord(TProp.terminal)] := PtrInt(@obj.ElementTerminal);
    PropertyFlags[ord(TProp.Terminal)] := [TPropertyFlag.NonNegative, TPropertyFlag.NonZero];

    // double properties (default type)
    PropertyOffset[ord(TProp.PTratio)] := PtrInt(@obj.ControlVars.PTRatio);
    PropertyOffset[ord(TProp.CTratio)] := PtrInt(@obj.ControlVars.CTRatio);
    PropertyOffset[ord(TProp.ONsetting)] := PtrInt(@obj.ControlVars.ON_Value);
    PropertyOffset[ord(TProp.OFFsetting)] := PtrInt(@obj.ControlVars.OFF_Value);
    
    PropertyOffset[ord(TProp.Delay)] := PtrInt(@obj.ControlVars.ONDelay);
    PropertyFlags[ord(TProp.Delay)] := [TPropertyFlag.Units_s, TPropertyFlag.NonNegative];

    PropertyOffset[ord(TProp.Vmax)] := PtrInt(@obj.ControlVars.Vmax);
    PropertyFlags[ord(TProp.Vmax)] := [TPropertyFlag.Units_V];

    PropertyOffset[ord(TProp.Vmin)] := PtrInt(@obj.ControlVars.Vmin);
    PropertyFlags[ord(TProp.Vmin)] := [TPropertyFlag.Units_V];

    PropertyOffset[ord(TProp.DelayOFF)] := PtrInt(@obj.ControlVars.OFFDelay);
    PropertyFlags[ord(TProp.DelayOFF)] := [TPropertyFlag.Units_s, TPropertyFlag.NonNegative];

    PropertyOffset[ord(TProp.DeadTime)] := PtrInt(@obj.ControlVars.DeadTime);
    PropertyFlags[ord(TProp.DeadTime)] := [TPropertyFlag.Units_s, TPropertyFlag.NonNegative];

    PropertyOffset[ord(TProp.pctMinkvar)] := PtrInt(@obj.FpctMinKvar);

    // boolean action
    PropertyType[ord(TProp.Reset)] := TPropertyType.BooleanActionProperty;
    PropertyOffset[ord(TProp.Reset)] := PtrInt(@DoReset);

    ActiveProperty := NumPropsThisClass;
    inherited DefineProperties();
end;

function TCapControl.NewObject(const ObjName: String; Activate: Boolean): Pointer;
var
    obj: TObj;
begin
    obj := TObj.Create(Self, ObjName);
    if Activate then 
        ActiveCircuit.SetActiveCktElement(obj);
    obj.ClassIndex := AddObjectToList(obj, Activate);
    Result := obj;
end;

procedure TCapControlObj.PropertySideEffects(Idx: Integer; previousIntVal: Integer; setterFlags: TDSSPropertySetterFlags);
begin
    // PF Controller changes
    if ControlType = PFCONTROL then
        with ControlVars do
            case Idx of
                ord(TProp.typ):
                begin
                    PFON_Value := 0.95;     // defaults
                    PFOFF_Value := 1.05;
                end;
                ord(TProp.ONsetting):
                begin
                    if (ON_Value >= -1.0) and (ON_Value <= 1.0) then
                    begin
                        if ON_Value < 0.0 then
                            PFON_Value := 2.0 + ON_Value
                        else
                            PFON_Value := ON_Value;
                    end
                    else
                    begin
                        DoSimpleMsg('Invalid PF ON value for "%s"', [FullName()], 353);
                    end;
                end;
                ord(TProp.OFFsetting):
                begin
                    if (OFF_Value >= -1.0) and (OFF_Value <= 1.0) then
                    begin
                        if OFF_Value < 0.0 then
                            PFOFF_Value := 2.0 + OFF_Value
                        else
                            PFOFF_Value := OFF_Value;
                    end
                    else
                    begin
                        DoSimpleMsg('Invalid PF OFF value for "%s"', [FullName()], 35301);
                    end;
                end;
            end;

    with ControlVars do
        case Idx of
            ord(TProp.CTPhase):
                if FCTPhase > FNphases then
                begin
                    DoSimpleMsg('Error: Monitored phase (%d) must be less than or equal to number of phases (%d). ', [FCTPhase, FNphases], 35302);
                    FCTPhase := 1;
                end;
            ord(TProp.PTPhase):
                if FPTPhase > FNphases then
                begin
                    DoSimpleMsg('Error: Monitored phase (%d) must be less than or equal to number of phases (%d). ', [FPTPhase, FNphases], 35303);
                    FPTPhase := 1;
                end;
            ord(TProp.Capacitor):
                if controlledElement <> NIL then
                    ControlVars.CapacitorName := controlledElement.FullName();
            ord(TProp.VBus):
            begin
                ControlVars.VOverrideBusName := DSSLowerCase(ControlVars.VOverrideBusName);
                ControlVars.VoverrideBusSpecified := TRUE;
            end;
            ord(TProp.UserModel):
            begin
                UserModel.SetName(UserModelNameStr);  // Connect to user written model
                IsUserModel := UserModel.Exists();
            end;
            ord(TProp.UserData):
                if UserModel.Exists() then
                    UserModel.Edit(UserModelEditStr);  // Send edit string to user model
        end;

    if IsUserModel then
        ControlType := USERCONTROL;

    inherited PropertySideEffects(Idx, previousIntVal, setterFlags);
end;

procedure TCapControlObj.MakeLike(OtherPtr: Pointer);
var
    Other: TObj;
begin
    inherited MakeLike(OtherPtr);
    Other := TObj(OtherPtr);
    FNPhases := Other.Fnphases;
    SetNConds(Other.FNConds); // Force Reallocation of terminal stuff

    ControlVars.CapacitorName := Other.ControlVars.CapacitorName;
    SetControlledElement(Other.controlledElement);  // Pointer to target circuit element
    SetMonitoredElement(Other.MonitoredElement);  // Pointer to target circuit element

    ElementTerminal := Other.ElementTerminal;
    with ControlVars do
    begin
        PTRatio := Other.ControlVars.PTRatio;
        CTRatio := Other.ControlVars.CTRatio;
        ControlType := Other.ControlType;
        PresentState := Other.ControlVars.PresentState;
        ShouldSwitch := Other.ControlVars.ShouldSwitch;
        CondOffset := Other.ControlVars.CondOffset;

        ON_Value := Other.ControlVars.ON_Value;
        OFF_Value := Other.ControlVars.OFF_Value;
        PFON_Value := Other.ControlVars.PFON_Value;
        PFOFF_Value := Other.ControlVars.PFOFF_Value;

        FCTPhase := Other.ControlVars.FCTPhase;
        FPTPhase := Other.ControlVars.FPTPhase;

        Voverride := Other.ControlVars.Voverride;
        VoverrideBusSpecified := Other.ControlVars.VoverrideBusSpecified;     // Added 8-11-11
        VOverrideBusName := Other.ControlVars.VOverrideBusName;
    end;

    UserModel.SetName(Other.UserModel.GetName());  // Connect to user written models
    UserModelNameStr := Other.UserModelNameStr;

    IsUserModel := Other.IsUserModel;

    FpctMinkvar := Other.FpctMinkvar;

    ShowEventLog := Other.ShowEventLog;
end;

constructor TCapControlObj.Create(ParClass: TDSSClass; const CapControlName: String);
begin
    inherited Create(ParClass, CapControlName);
    DSSObjType := ParClass.DSSClassType;

    FNPhases := 3;  // Directly set conds and phases
    FNConds := 3;
    SetNTerms(1);  // this forces allocation of terminals and conductors in base class
    ctrlSignalShape := NIL;

    with ControlVars do
    begin
        FCTPhase := 1;
        FPTPhase := 1;

        PTRatio := 60.0;
        CTRatio := 60.0;
        ControlType := CURRENTCONTROL;
        ONDelay := 15.0;
        OFFDelay := 15.0;
        DeadTime := 300.0;
        LastOpenTime := -DeadTime;

        ON_Value := 300.0;
        OFF_Value := 200.0;

        PFON_Value := 0.95;
        PFOFF_Value := 1.05;

        Voverride := FALSE;
        VoverrideEvent := FALSE;
        VoverrideBusSpecified := FALSE;
        VOverrideBusName := '';   // This is not in public data Struct at this time

        Vmax := 126;
        Vmin := 115;
        PresentState := CTRL_CLOSE;

        ShouldSwitch := FALSE;
        Armed := FALSE;
        SetPendingChange(CTRL_NONE);
    end;

    PublicDataStruct := @ControlVars;   // So User-written models can access
    PublicDataSize := Sizeof(TCapControlVars);

    SetControlledElement(NIL);
    ElementTerminal := 1;
    ControlVars.CapacitorName := '';
    SetMonitoredElement(NIL);

    FpctMinkvar := 50.0;

    IsUserModel := FALSE;
    UserModel := TCapUserControl.Create(DSS);   // Inits handles, FID
    UserModelNameStr := '';

    ControlVars.ControlActionHandle := 0;

    cBuffer := NIL; // Complex buffer

    DSSObjType := ParClass.DSSClassType; //cap_CONTROL;

   //  RecalcElementData();
end;

destructor TCapControlObj.Destroy;
begin
    ControlVars.CapacitorName := '';
    if Assigned(cBuffer) then
        ReallocMem(cBuffer, 0);
    try
        UserModel.Free;
    finally
        UserModel := NIL; // do nothing
    end;
    inherited Destroy;
end;

procedure TCapControlObj.RecalcElementData();
var
    effElement: TDSSCktElement = NIL;
begin
    // Check for existence of capacitor

    // 5-21-01 RCD moved this section ahead of monitored element so Nphases gets defined first

    if controlledElement = NIL then
        raise Exception.Create(Format(_('"%s": "Capacitor" is not set, aborting.'), [FullName()]));

    // Both capacitor and monitored element must already exist
    ControlledCapacitor := controlledElement as TCapacitorObj;
    FNphases := controlledElement.NPhases;  // Force number of phases to be same   Added 5/21/01  RCD
    SetNConds(FNphases);
    controlledElement.SetActiveTerminalIdx(1);  // Make the 1 st terminal active
    // Get control synched up with capacitor
    controlledElement.SetConductorClosed(0, ControlVars.AvailableSteps <> ControlledCapacitor.NumSteps());
    if controlledElement.ConductorClosed(0)      // Check state of phases of active terminal
    then
        ControlVars.PresentState := CTRL_CLOSE
    else
        ControlVars.PresentState := CTRL_OPEN;

    ControlVars.InitialState := ControlVars.PresentState;

    if (ControlType <> FOLLOWCONTROL) then
    begin
        if MonitoredElement = NIL then
            raise Exception.Create(Format(_('%s: "Element" is not set, aborting.'), [FullName()]));
        effElement := MonitoredElement;
    end
    else
    begin
        effElement := controlledElement;
        // force terminal to 1 if no monitored element is provided
        ElementTerminal := 1;
    end;

    if ElementTerminal > effElement.NTerms() then
    begin
        DoErrorMsg(FullName(),
            Format(_('Terminal number %d does not exist in "%s".'), [ElementTerminal, effElement.FullName()]),
            _('Re-specify terminal number.'), 362);
        Exit;
    end;

    // Sets name of i-th terminal's connected bus in CapControl's buslist
    Setbus(1, effElement.GetBus(ElementTerminal));
    // Allocate a buffer big enough to hold everything from the monitored element
    ReAllocMem(cBuffer, SizeOF(cbuffer[1]) * effElement.Yorder);
    ControlVars.CondOffset := (ElementTerminal - 1) * effElement.NConds(); // for speedy sampling

    // Alternative override bus
    if ControlVars.VoverrideBusSpecified then
        with ControlVars do
        begin
            VOverrideBusIndex := ActiveCircuit.BusList.Find(VOverrideBusName);
            if VOverrideBusIndex = 0 then
            begin
                DoSimpleMsg('%s: Voltage override Bus "%s" not found. Did you wait until buses were defined? Reverting to default.', [FullName(), VOverrideBusName], 10361);
                VoverrideBusSpecified := FALSE;
            end;

        end;

    // User model property update, if necessary
    if UserModel.Exists() then
        UserModel.UpdateModel;  // Checks for existence and Selects
end;

procedure TCapControlObj.MakePosSequence();
var
    effElement: TDSSCktElement = NIL;
begin
    // NOTE: Calling RecalcElementData would achieved what's done here and more

    if controlledElement <> NIL then
    begin
        SetEnabled(controlledElement.Enabled());
        FNphases := controlledElement.NPhases;
        SetNConds(FNphases);
    end;
    if MonitoredElement <> NIL then
    begin
        effElement := MonitoredElement;
    end
    else
    begin
        effElement := controlledElement;
        // force terminal to 1 if no monitored element is provided
        ElementTerminal := 1;
    end;

    if effElement <> NIL then
    begin
        // Sets name of i-th terminal's connected bus in CapControl's buslist
        Setbus(1, effElement.GetBus(ElementTerminal));
        // Allocate a buffer big enough to hold everything from the monitored element
        ReAllocMem(cBuffer, SizeOF(cbuffer[1]) * effElement.Yorder);
        ControlVars.CondOffset := (ElementTerminal - 1) * effElement.NConds(); // for speedy sampling
    end;

    inherited;
end;

procedure TCapControlObj.GetBusVoltages(pBus: TDSSBus; Buff: pComplexArray);
var
    j: Integer;
begin
    if Assigned(pBus.Vbus) then    // uses nphases from CapControlObj
        for j := 1 to nPhases do //TODO (@meira) check if nphases is ambiguous
            Buff[j] := ActiveCircuit.Solution.NodeV[pBus.GetRef(j)];
end;

procedure TCapControlObj.GetControlCurrent(var ControlCurrent: Double);
// Get current to control on based on type of control specified.
var
    i: Integer;
begin
    with ControlVars do
        case FCTphase of
            AVGPHASES:
            begin
                ControlCurrent := 0.0;     // Get avg of all phases
                for i := (1 + CondOffset) to (Fnphases + CondOffset) do
                    ControlCurrent := ControlCurrent + Cabs(cBuffer[i]);
                ControlCurrent := ControlCurrent / Fnphases / CTRatio;
            end;
            MAXPHASE:
            begin
                ControlCurrent := 0.0;     // Get max of all phases
                for i := (1 + CondOffset) to (Fnphases + CondOffset) do
                    ControlCurrent := max(ControlCurrent, Cabs(cBuffer[i]));
                ControlCurrent := ControlCurrent / CTRatio;
            end;
            MINPHASE:
            begin
                ControlCurrent := 1.0e50;     // Get min of all phases
                for i := (1 + CondOffset) to (Fnphases + CondOffset) do
                    ControlCurrent := min(ControlCurrent, Cabs(cBuffer[i]));
                ControlCurrent := ControlCurrent / CTRatio;
            end;
        else
            // Just use one phase because that's what most controls do.
            ControlCurrent := Cabs(cBuffer[FCTphase]) / CTRatio;  // monitored phase only
        end;
end;

procedure TCapControlObj.DoPendingAction(const Code, ProxyHdl: Integer);
begin
    controlledElement.SetActiveTerminalIdx(1);  // Set active terminal of capacitor to terminal 1

    // Allow user control to do something
    case ControlType of
        USERCONTROL:
            if UserModel.Exists() then
            begin
                UserModel.DoPending(Code, ProxyHdl);
                // If control action changes last step in service, force update of Yprim and Fstates array
                ControlledCapacitor.SetLastStepInService(ControlVars.LastStepInService);
                // Usermodel could override Pending change so the rest of this procedure is ignored.
            end;
    end;

    with ControlVars do
        case PendingChange() of
            CTRL_OPEN:
                case ControlledCapacitor.NumSteps() of
                    1:
                    begin
                        if PresentState = CTRL_CLOSE then
                        begin
                            controlledElement.SetConductorClosed(0, FALSE);  // Open all phases of active terminal
                            ControlledCapacitor.SubtractStep;

                            if ShowEventLog then
                                AppendtoEventLog(controlledElement.FullName(), '**Opened**');
                            PresentState := CTRL_OPEN;
                            LastOpenTime := ActiveCircuit.Solution.DynaVars.t + 3600.0 * ActiveCircuit.Solution.DynaVars.intHour;
                        end;
                    end;
                else
                    if PresentState = CTRL_CLOSE then
                    begin      // Do this only if at least one step is closed
                        if not ControlledCapacitor.SubtractStep then
                        begin
                            PresentState := CTRL_OPEN;
                            controlledElement.SetConductorClosed(0, FALSE);   // Open all phases of active terminal
                            if ShowEventLog then
                                AppendtoEventLog(controlledElement.FullName(), '**Opened**');
                        end
                        else
                        if ShowEventLog then
                            AppendtoEventLog(controlledElement.FullName(), '**Step Down**');
                    end;
                end;
            CTRL_CLOSE:
            begin
                if PresentState = CTRL_OPEN then
                begin
                    controlledElement.SetConductorClosed(0, TRUE);    // Close all phases of active terminal
                    if ShowEventLog then
                        AppendtoEventLog(controlledElement.FullName(), '**Closed**');
                    PresentState := CTRL_CLOSE;
                    ControlledCapacitor.AddStep;
                end
                else
                begin
                    if ControlledCapacitor.AddStep then
                        if ShowEventLog then
                            AppendtoEventLog(controlledElement.FullName(), '**Step Up**');
                end;
            end;
        else
            // Do Nothing for NONE if the control has reset
        end;

    with ControlVars do
    begin
        VoverrideEvent := FALSE;
        ShouldSwitch := FALSE;
        Armed := FALSE;   // reset control
    end;
end;

procedure TCapControlObj.GetControlVoltage(var ControlVoltage: Double);
// Get Voltage used for voltage control based on specified options
var
    i: Integer;

    function NextDeltaPhase(iphs: Integer): Integer;
    begin
        Result := iphs + 1;
        if Result > Fnphases then
            Result := 1;
    end;

begin
    with ControlVars do
        case FPTphase of
            AVGPHASES:
            begin
                ControlVoltage := 0.0;
                for i := 1 to MonitoredElement.NPhases do
                    ControlVoltage := ControlVoltage + Cabs(cBuffer[i]);
                ControlVoltage := ControlVoltage / MonitoredElement.NPhases / PTRatio;
            end;
            MAXPHASE:
            begin
                ControlVoltage := 0.0;
                for i := 1 to MonitoredElement.NPhases do
                    ControlVoltage := Max(ControlVoltage, Cabs(cBuffer[i]));
                ControlVoltage := ControlVoltage / PTRatio;
            end;
            MINPHASE:
            begin
                ControlVoltage := 1.0E50;
                for i := 1 to MonitoredElement.NPhases do
                    ControlVoltage := Min(ControlVoltage, Cabs(cBuffer[i]));
                ControlVoltage := ControlVoltage / PTRatio;
            end;
        else
            // Just use one phase because that's what most controls do.
            // Use L-L aB if capacitor is delta connected!!
            case TCapacitorObj(controlledElement).Connection of
                TCapacitorConnection.Delta:
                    ControlVoltage := Cabs(cBuffer[FPTPhase] - cBuffer[NextDeltaPhase(FPTPhase)]) / PTRatio;
            else
                ControlVoltage := Cabs(cBuffer[FPTPhase]) / PTRatio;     // Wye - Default
            end;
        end;
end;

procedure TCapControlObj.Sample();
var
    CurrTest,
    Vtest,
    NormalizedTime,
    nextState,
    Q: Double;
    S: Complex;
    PF: Double;
    Sabs: Double;

    function PF1to2(const Spower: Complex): Double;   // return PF in range of 1 to 2
    begin
        Sabs := Cabs(Spower);
        if Sabs <> 0.0 then
            Result := abs(Spower.re) / Sabs
        else
            Result := 1.0;  // default to unity
        if Spower.im < 0.0 then
            Result := 2.0 - Result;
    end;

begin
    controlledElement.SetActiveTerminalIdx(1);
    if controlledElement.ConductorClosed(0)      // Check state of phases of active terminal
    then
        ControlVars.PresentState := CTRL_CLOSE
    else
        ControlVars.PresentState := CTRL_OPEN;

    with ControlVars do
    begin
        ShouldSwitch := FALSE;

        // First Check voltage override
        if Voverride then
            if ControlType <> VOLTAGECONTROL then
            begin  // Don't bother for voltage control

                if VoverrideBusSpecified then
                begin
                    GetBusVoltages(ActiveCircuit.Buses[VOverrideBusIndex], cBuffer);
                end
                else
                    MonitoredElement.GetTermVoltages(ElementTerminal, cBuffer);

                GetControlVoltage(Vtest);

                case PresentState of
                    CTRL_OPEN:
                        if Vtest < VMin then
                        begin
                            SetPendingChange(CTRL_CLOSE);
                            ShouldSwitch := TRUE;
                            VoverrideEvent := TRUE;
                            if ShowEventLog then
                                AppendtoEventLog(controlledElement.FullName(), Format('Low Voltage Override: %.8g V', [Vtest]));
                        end;
                    CTRL_CLOSE:
                        if Vtest > Vmax then
                        begin
                            SetPendingChange(CTRL_OPEN);
                            ShouldSwitch := TRUE;
                            VoverrideEvent := TRUE;
                            if ShowEventLog then
                                AppendtoEventLog(controlledElement.FullName(), Format('High Voltage Override: %.8g V', [Vtest]));
                        end;
                end;
            end;

        if not ShouldSwitch then   // Else skip other control evaluations
            case ControlType of
                CURRENTCONTROL:
                begin
                    // Check largest Current of all phases of monitored element
                    MonitoredElement.GetCurrents(cBuffer);

                    GetControlCurrent(CurrTest);


                    case PresentState of
                        CTRL_OPEN:
                            if CurrTest > ON_Value then
                            begin
                                SetPendingChange(CTRL_CLOSE);
                                ShouldSwitch := TRUE;
                            end
                            else // Reset
                                SetPendingChange(CTRL_NONE);
                        CTRL_CLOSE:
                            if CurrTest < OFF_Value then
                            begin
                                SetPendingChange(CTRL_OPEN);
                                ShouldSwitch := TRUE;
                            end
                            else
                            if ControlledCapacitor.AvailableSteps > 0 then
                            begin
                                if CurrTest > ON_Value then
                                begin
                                    SetPendingChange(CTRL_CLOSE);
                                    ShouldSwitch := TRUE;
                                end;
                            end
                            else // Reset
                                SetPendingChange(CTRL_NONE);
                    end;
                end;

                VOLTAGECONTROL:
                begin
                    MonitoredElement.GetTermVoltages(ElementTerminal, cBuffer);

                    GetControlVoltage(Vtest);

                    case PresentState of
                        CTRL_OPEN:
                            if Vtest < ON_Value then
                            begin
                                SetPendingChange(CTRL_CLOSE);
                                ShouldSwitch := TRUE;
                            end
                            else // Reset
                                SetPendingChange(CTRL_NONE);
                        CTRL_CLOSE:
                        begin
                            SetPendingChange(CTRL_NONE);
                            if Vtest > OFF_Value then
                            begin
                                SetPendingChange(CTRL_OPEN);
                                ShouldSwitch := TRUE;
                            end
                            else
                            if ControlledCapacitor.AvailableSteps > 0 then
                            begin
                                if Vtest < ON_Value then
                                begin
                                    SetPendingChange(CTRL_CLOSE);
                                    ShouldSwitch := TRUE;
                                end
                            end;
                        end;
                    end;
                end;

                KVARCONTROL:
                begin
                    //----MonitoredElement.SetActiveTerminalIdx(ElementTerminal);
                    S := MonitoredElement.Power(ElementTerminal);
                    Q := S.im * 0.001;  // kvar

                    case PresentState of
                        CTRL_OPEN:
                            if Q > ON_Value then
                            begin
                                SetPendingChange(CTRL_CLOSE);
                                ShouldSwitch := TRUE;
                            end
                            else // Reset
                                SetPendingChange(CTRL_NONE);
                        CTRL_CLOSE:
                            if Q < OFF_Value then
                            begin
                                SetPendingChange(CTRL_OPEN);
                                ShouldSwitch := TRUE;
                            end
                            else
                            if ControlledCapacitor.AvailableSteps > 0 then
                            begin
                                if Q > ON_Value then
                                begin
                                    SetPendingChange(CTRL_CLOSE);  // We can go some more
                                    ShouldSwitch := TRUE;
                                end;
                            end
                            else // Reset
                                SetPendingChange(CTRL_NONE);
                    end;
                end;
                USERCONTROL:
                    if UserModel.Exists() then   // selects the model associated with this control
                    begin
                        // Load up test data into the public data record
                        SampleP := MonitoredElement.Power(ElementTerminal) * 0.001;  // kW kvar

                        MonitoredElement.GetTermVoltages(ElementTerminal, cBuffer);
                        GetControlVoltage(SampleV);

                        MonitoredElement.GetCurrents(cBuffer);
                        GetControlCurrent(SampleCurr);

                        NumCapSteps := ControlledCapacitor.NumSteps();
                        AvailableSteps := ControlledCapacitor.AvailableSteps();
                        LastStepInService := ControlledCapacitor.LastStepInService();

                        UserModel.Sample();   // Sets the switching flags
                    end;
                TIMECONTROL:
                begin
                    NormalizedTime := ActiveCircuit.Solution.TimeOfDay(true);
                    case PresentState of
                        CTRL_OPEN:
                            if OFF_Value > ON_Value then
                            begin
                                if (NormalizedTime >= ON_Value) and (NormalizedTime < OFF_Value) then
                                begin
                                    SetPendingChange(CTRL_CLOSE);
                                    ShouldSwitch := TRUE;
                                end
                                else // Reset
                                    SetPendingChange(CTRL_NONE);
                            end
                            else
                            begin    // OFF time is next day
                                if (NormalizedTime >= ON_Value) and (NormalizedTime < 24.0) then
                                begin
                                    SetPendingChange(CTRL_CLOSE);
                                    ShouldSwitch := TRUE;
                                end
                                else // Reset
                                    SetPendingChange(CTRL_NONE);
                            end;

                        CTRL_CLOSE:
                            if OFF_Value > ON_Value then
                            begin
                                if (NormalizedTime >= OFF_Value) or (NormalizedTime < ON_Value) then
                                begin
                                    SetPendingChange(CTRL_OPEN);
                                    ShouldSwitch := TRUE;
                                end
                                else
                                if ControlledCapacitor.AvailableSteps > 0 then
                                begin
                                    if (NormalizedTime >= ON_Value) and (NormalizedTime < OFF_Value) then
                                    begin
                                        SetPendingChange(CTRL_CLOSE);  // We can go some more
                                        ShouldSwitch := TRUE;
                                    end;
                                end
                                else // Reset
                                    SetPendingChange(CTRL_NONE);
                            end
                            else
                            begin  // OFF time is next day
                                if (NormalizedTime >= OFF_Value) and (NormalizedTime < ON_Value) then
                                begin
                                    SetPendingChange(CTRL_OPEN);
                                    ShouldSwitch := TRUE;
                                end
                                else
                                if ControlledCapacitor.AvailableSteps > 0 then
                                begin
                                    if (NormalizedTime >= ON_Value) and (NormalizedTime < 24.0) then
                                    begin
                                        SetPendingChange(CTRL_CLOSE);  // We can go some more
                                        ShouldSwitch := TRUE;
                                    end;
                                end
                                else // Reset
                                    SetPendingChange(CTRL_NONE);
                            end;
                    end;
                end;

                PFCONTROL: // PF
                begin
                      //----MonitoredElement.SetActiveTerminalIdx(ElementTerminal);
                    S := MonitoredElement.Power(ElementTerminal);
                    PF := PF1to2(S);

                    // PF is in range of 0 .. 2;  Leading is 1..2
                    // When turning on make sure there is at least half the kvar of the bank

                    case PresentState of
                        CTRL_OPEN:
                            if (PF < PFON_Value) and (S.im * 0.001 > ControlledCapacitor.Totalkvar * FpctMinkvar * 0.01) // make sure we don't go too far leading
                            then
                            begin
                                SetPendingChange(CTRL_CLOSE);
                                ShouldSwitch := TRUE;
                            end
                            else // Reset
                                SetPendingChange(CTRL_NONE);
                        CTRL_CLOSE:
                            if PF > PFOFF_Value then
                            begin
                                SetPendingChange(CTRL_OPEN);
                                ShouldSwitch := TRUE;
                            end
                            else
                            if ControlledCapacitor.AvailableSteps > 0 then
                            begin
                                if (PF < PFON_Value) and (S.im * 0.001 > ControlledCapacitor.Totalkvar / ControlledCapacitor.NumSteps() * 0.5) then
                                begin
                                    SetPendingChange(CTRL_CLOSE);  // We can go some more
                                    ShouldSwitch := TRUE;
                                end;
                            end
                            else // Reset
                                SetPendingChange(CTRL_NONE);
                    end;

                end;

                FOLLOWCONTROL:
                begin
                    if ctrlSignalShape = NIL then
                    begin
                        DoSimpleMsg('%s: Type is set to "Follow", but not "ControlSignal" was provided. Aborting solution.', [self.FullName()], 10362);
                        DSS.SetSolutionAbort(true);
                        Exit;
                    end;

                    nextState := ctrlSignalShape.MultAtHour(ActiveCircuit.Solution.DynaVars.dblHour).re;
                    if not ((nextState <> 0) xor (PresentState = CTRL_OPEN)) then
                    begin
                        if PresentState = CTRL_OPEN then
                            SetPendingChange(CTRL_CLOSE)
                        else
                            SetPendingChange(CTRL_OPEN);
                        ShouldSwitch := TRUE;
                    end;
                end;
            end;
    end;
    with ControlVars do
    begin
        if ShouldSwitch and not Armed then
        begin
            if PendingChange() = CTRL_CLOSE then
            begin
                if (ActiveCircuit.Solution.DynaVars.t + ActiveCircuit.Solution.DynaVars.intHour * 3600.0 - LastOpenTime) < DeadTime then // delay the close operation
                    TimeDelay := Max(ONDelay, (Deadtime + ONDelay) - (ActiveCircuit.Solution.DynaVars.t + ActiveCircuit.Solution.DynaVars.intHour * 3600.0 - LastOpenTime))
                else
                    TimeDelay := ONDelay;
            end
            else
                TimeDelay := OFFDelay;
            ControlActionHandle := ActiveCircuit.ControlQueue.Push(TimeDelay, PendingChange(), 0, Self);
            Armed := TRUE;
            if ShowEventLog then
                AppendtoEventLog(controlledElement.FullName(), Format('**Armed**, Delay= %.5g sec', [TimeDelay]));
        end;

        if Armed and (PendingChange() = CTRL_NONE) then
        begin
            ActiveCircuit.ControlQueue.Delete(ControlActionHandle);
            Armed := FALSE;
            if ShowEventLog then
                AppendtoEventLog(controlledElement.FullName(), '**Reset**');
        end;
    end;  // With
end;

function TCapControlObj.PendingChange(): EControlAction;
begin
    Result := ControlVars.FPendingChange;
end;

procedure TCapControlObj.Reset();
begin
    SetPendingChange(CTRL_NONE);
    controlledElement.SetActiveTerminalIdx(1);
    with ControlVars do
    begin
        case InitialState of
            CTRL_OPEN:
                controlledElement.SetConductorClosed(0, FALSE);   // Open all phases of active terminal
            CTRL_CLOSE:
                controlledElement.SetConductorClosed(0, TRUE);    // Close all phases of active terminal
        end;
        ShouldSwitch := FALSE;
        LastOpenTime := -DeadTime;
        PresentState := InitialState;
    end;
end;

procedure TCapControlObj.SetPendingChange(const Value: EControlAction);
begin
    ControlVars.FPendingChange := Value;
    DblTraceParameter := Integer(Value);
end;

procedure TCapControlObj.SetEnabled(Value: WordBool);
begin
    // Do nothing else besides toggling the flag,
    // we don't need BusNameRedefined from CktElement.pas
    FEnabled := Value;
end;

finalization
    TypeEnum.Free;
end.
