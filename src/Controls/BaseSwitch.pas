unit BaseSwitch;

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
    DSSUcomplex;

type

    TBaseSwitchObj = class(TControlElem)
    PUBLIC
        PresentStates: PControlActionArray;
        NormalStates: PControlActionArray;
        Locked: LongBool;
        NormalStateSet: Boolean;
        RatedCurrent: Double;
        DebugTrace: LongBool;
        MonitoredElementTerminal: Integer;
        stateNPhases: Integer;

        PreviousControlledElement: TDSSCktElement;

        constructor Create(ParClass: TDSSClass; const ObjName: String);
        destructor Destroy; OVERRIDE;
        procedure MakeLike(OtherPtr: Pointer); override;
        procedure SetEnabled(Value: WordBool); OVERRIDE;
        procedure SyncState(fromObjToCtrl: Boolean = false); override;
    end;

    procedure DoAction(obj: TBaseSwitchObj; action: EControlAction);
    function GetStateSize(obj: TBaseSwitchObj): Integer;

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
    TObj = TBaseSwitchObj;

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

    for i := 1 to obj.FNConds do
    begin
        obj.PresentStates[i] := action;
    end;
    obj.SyncState();
end;

function GetStateSize(obj: TObj): Integer;
begin
    Result := obj.FNPhases;
    if obj.controlledElement <> NIL then
        Result := Min(Result, obj.controlledElement.NPhases);
end;

procedure TBaseSwitchObj.MakeLike(OtherPtr: Pointer);
var
    Other: TObj;
    i: Integer;
begin
    inherited MakeLike(OtherPtr);
    Other := TObj(OtherPtr);
    FNPhases := Other.Fnphases;
    SetNConds(Other.FNConds); // Force Reallocation of terminal stuff

    ElementTerminal := Other.ElementTerminal;
    SetControlledElement(Other.ControlledElement);  // Pointer to target circuit element

    TimeDelay := Other.TimeDelay;
    Locked := Other.Locked;

    ReAllocMem(PresentStates, stateNPhases * SizeOf(EControlAction));
    ReAllocMem(NormalStates, stateNPhases * SizeOf(EControlAction));
    for i := 1 to stateNPhases do
    begin
        PresentStates[i] := Other.PresentStates[i];
        NormalStates[i] := Other.NormalStates[i];
    end;

    RatedCurrent := Other.RatedCurrent;
end;

constructor TBaseSwitchObj.Create(ParClass: TDSSClass; const ObjName: String);
var
    i: Integer;
begin
    inherited Create(ParClass, ObjName);
    DSSObjType := ParClass.DSSClassType;

    PresentStates := NIL;
    NormalStates := NIL;

    FNPhases := 3;  // Directly set conds and phases
    SetNTerms(1);  // this forces allocation of terminals and conductors in base class
    SetNConds(FNPhases);

    DebugTrace := False;

    PreviousControlledElement := NIL;
    SetControlledElement(NIL);
    ElementTerminal := 1;

    MonitoredElementTerminal := 1;
    SetMonitoredElement(NIL);
    PreviousControlledElement := NIL;
    stateNPhases := 3;
    ReAllocMem(PresentStates, stateNPhases * SizeOf(EControlAction));
    ReAllocMem(NormalStates, stateNPhases * SizeOf(EControlAction));

    for i := 1 to FNConds do
    begin
        PresentStates[i] := CTRL_CLOSE;
        NormalStates[i] := CTRL_CLOSE;
    end;

    NormalStateSet := false;

    Locked := FALSE;
    RatedCurrent := 0.0;
end;

destructor TBaseSwitchObj.Destroy;
begin
    ReAllocMem(PresentStates, 0);
    ReAllocMem(NormalStates, 0);

    inherited Destroy;
end;

procedure TBaseSwitchObj.SetEnabled(Value: WordBool);
begin
    // Do nothing else besides toggling the flag,
    // we don't need BusNameRedefined from CktElement.pas
    FEnabled := Value;
end;

procedure TBaseSwitchObj.SyncState(fromObjToCtrl: Boolean = false);
var
    i: Integer;
    prevNPhases: Integer;
begin
    if controlledElement = NIL then
        Exit;

    prevNPhases := stateNPhases;
    stateNPhases := controlledElement.NPhases;
    if prevNPhases <> stateNPhases then
    begin
        ReAllocMem(PresentStates, stateNPhases * SizeOf(EControlAction));
        ReAllocMem(NormalStates, stateNPhases * SizeOf(EControlAction));

        if stateNPhases > prevNPhases then
        begin
            for i := prevNPhases + 1 to stateNPhases do
            begin
                PresentStates[i] := PresentStates[prevNPhases];
                NormalStates[i] := NormalStates[prevNPhases];
            end;
        end;
    end;

    controlledElement.SetActiveTerminalIdx(ElementTerminal);

    // Include(controlledElement.Flags, Flg.HasSwtControl);  // For Reliability calcs
    // attach controller bus to the switch bus - no space allocated for monitored variables
    // Setbus(1, controlledElement.GetBus(ElementTerminal));

    if fromObjToCtrl then
    begin
        for i := 1 to stateNPhases do
        begin
            if not controlledElement.ConductorClosed(i) then
                PresentStates[i]:= CTRL_OPEN
            else
                PresentStates[i]:= CTRL_CLOSE;
        end;
        Exit;
    end;

    for i := 1 to stateNPhases do
    begin
        controlledElement.SetConductorClosed(i, PresentStates[i] <> CTRL_OPEN);
    end;
end;


end.
