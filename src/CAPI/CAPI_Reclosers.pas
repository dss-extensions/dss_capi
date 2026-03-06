unit CAPI_Reclosers;

interface

uses
    CAPI_Utils,
    CAPI_Types;

procedure Reclosers_Get_AllNames(var ResultPtr: PPAnsiChar; ResultCount: PAPISize); CDECL;
function Reclosers_Get_Count(): Integer; CDECL;
function Reclosers_Get_First(): Integer; CDECL;
function Reclosers_Get_Name(): PAnsiChar; CDECL;
function Reclosers_Get_Next(): Integer; CDECL;
procedure Reclosers_Set_Name(const Value: PAnsiChar); CDECL;
function Reclosers_Get_MonitoredTerm(): Integer; CDECL;
procedure Reclosers_Set_MonitoredTerm(Value: Integer); CDECL;
function Reclosers_Get_SwitchedObj(): PAnsiChar; CDECL;
procedure Reclosers_Set_SwitchedObj(const Value: PAnsiChar); CDECL;
function Reclosers_Get_MonitoredObj(): PAnsiChar; CDECL;
function Reclosers_Get_SwitchedTerm(): Integer; CDECL;
procedure Reclosers_Set_MonitoredObj(const Value: PAnsiChar); CDECL;
procedure Reclosers_Set_SwitchedTerm(Value: Integer); CDECL;
function Reclosers_Get_NumFast(): Integer; CDECL;
procedure Reclosers_Get_RecloseIntervals(var ResultPtr: PDouble; ResultCount: PAPISize); CDECL;
procedure Reclosers_Get_RecloseIntervals_GR(); CDECL;
function Reclosers_Get_Shots(): Integer; CDECL;
procedure Reclosers_Set_NumFast(Value: Integer); CDECL;
procedure Reclosers_Set_Shots(Value: Integer); CDECL;
function Reclosers_Get_PhaseTrip(): Double; CDECL;
procedure Reclosers_Set_PhaseTrip(Value: Double); CDECL;
function Reclosers_Get_GroundTrip(): Double; CDECL;
procedure Reclosers_Set_GroundTrip(Value: Double); CDECL;
procedure Reclosers_Close(); CDECL;
procedure Reclosers_Open(); CDECL;
function Reclosers_Get_idx(): Integer; CDECL;
procedure Reclosers_Set_idx(Value: Integer); CDECL;
procedure Reclosers_Reset(); CDECL;
function Reclosers_Get_NormalState(): Integer; CDECL;
procedure Reclosers_Set_NormalState(Value: Integer); CDECL;
function Reclosers_Get_State(): Integer; CDECL;
procedure Reclosers_Set_State(Value: Integer); CDECL;
function Reclosers_Get_Pointer(): Pointer; CDECL;

//OLD / RENAMED
function Reclosers_Get_PhaseInst(): Double; CDECL; // now Reclosers_Get_PhInst
procedure Reclosers_Set_PhaseInst(Value: Double); CDECL; // now Reclosers_Set_PhInst
function Reclosers_Get_GroundInst(): Double; CDECL; // now Reclosers_Get_GndInst
procedure Reclosers_Set_GroundInst(Value: Double); CDECL; // now Reclosers_Set_GndInst

// AltDSS Future Features
//NEW
function Reclosers_Get_GndFastPickup(): Double; CDECL;
function Reclosers_Get_GndSlowPickup(): Double; CDECL;
function Reclosers_Get_InterruptingRating(): Double; CDECL;
function Reclosers_Get_PhFastPickup(): Double; CDECL;
function Reclosers_Get_PhSlowPickup(): Double; CDECL;
function Reclosers_Get_RatedCurrent(): Double; CDECL;
procedure Reclosers_Get_NormalStates(var ResultPtr: PPAnsiChar; ResultCount: PAPISize); CDECL;
procedure Reclosers_Get_States(var ResultPtr: PPAnsiChar; ResultCount: PAPISize); CDECL;
procedure Reclosers_Set_GndFastPickup(Value: Double); CDECL;
procedure Reclosers_Set_GndSlowPickup(Value: Double); CDECL;
procedure Reclosers_Set_InterruptingRating(Value: Double); CDECL;
procedure Reclosers_Set_NormalStates(ValuePtr: PPAnsiChar; ValueCount: TAPISize); CDECL;
procedure Reclosers_Set_PhFastPickup(Value: Double); CDECL;
procedure Reclosers_Set_PhSlowPickup(Value: Double); CDECL;
procedure Reclosers_Set_RatedCurrent(Value: Double); CDECL;
procedure Reclosers_Set_States(ValuePtr: PPAnsiChar; ValueCount: TAPISize); CDECL;

implementation

uses
    CAPI_Constants,
    DSSObject,
    CktElement,
    ControlElem,
    Executive,
    Sysutils,
    Recloser,
    Recloser_future,
    DSSPointerList,
    DSSGlobals,
    DSSClassDefs,
    DSSClass,
    DSSHelper,
    DSSObjectHelper;

type
    TObj = Recloser.TRecloserObj;
    TObj2 = Recloser_future.TRecloserObj;
    TProp1 = Recloser.TRecloserProp;
    TProp2 = Recloser_future.TRecloserProp;

//------------------------------------------------------------------------------
function _activeObj(DSS: TDSSContext; out obj1: TObj; out obj2: TObj2; exclusive: Integer=0): Boolean; inline;
begin
    Result := False;
    obj1 := NIL;
    obj2 := NIL;

    if InvalidCircuit(DSS) then
        Exit;

    if (DSS.ActiveCircuit.Reclosers.Active = NIL) then
    begin
        if DSS_CAPI_EXT_ERRORS then
        begin
            DoSimpleMsg(DSS, 'No active %s object found! Activate one and retry.', ['Recloser'], 8989);
        end;
        Exit;
    end;

    if (TDSSObject(DSS.ActiveCircuit.Reclosers.Active) is TObj) then
        obj1 := DSS.ActiveCircuit.Reclosers.Active
    else if (TDSSObject(DSS.ActiveCircuit.Reclosers.Active) is TObj2) then
        obj2 := DSS.ActiveCircuit.Reclosers.Active;

    if (exclusive = 1) and (obj1 = NIL) then
    begin
        obj2 := NIL;
        DoSimpleMsg(DSS, 'This function is not available with FutureFeatures on.', 8983);
        Exit;
    end;
    if (exclusive = 2) and (obj2 = NIL) then
    begin
        obj1 := NIL;
        DoSimpleMsg(DSS, 'This function is not available with FutureFeatures off.', 8982);
        Exit;
    end;
    Result := True;
end;
//------------------------------------------------------------------------------
function _reclosers_get_double(DSS: TDSSContext; const idx1: Integer; const idx2: Integer; def: Double = 0.0): Double;
var
    elem: TObj;
    elem2: TObj2;
    sel: Integer;
begin
    Result := def;
    sel := 0;
    if idx1 = 0 then
        sel := 2
    else if idx2 = 0 then
        sel := 1;

    if not _activeObj(DSS, elem, elem2, sel) then
        Exit;
    if elem <> NIL then
        Result := elem.GetDouble(idx1)
    else
        Result := elem2.GetDouble(idx2);
end;
//------------------------------------------------------------------------------
function _reclosers_get_integer(DSS: TDSSContext; const idx1: Integer; const idx2: Integer; def: Integer = 0): Integer;
var
    elem: TObj;
    elem2: TObj2;
    sel: Integer;
begin
    Result := def;
    sel := 0;
    if idx1 = 0 then
        sel := 2
    else if idx2 = 0 then
        sel := 1;

    if not _activeObj(DSS, elem, elem2, sel) then
        Exit;
    if elem <> NIL then
        Result := elem.GetInteger(idx1)
    else
        Result := elem2.GetInteger(idx2);
end;
//------------------------------------------------------------------------------
procedure Set_Parameter(DSS: TDSSContext; const idx1: Integer; const idx2: Integer; const val: String); overload;
var
    elem: TObj;
    elem2: TObj2;
    sel: Integer;
begin
    sel := 0;
    if idx1 = 0 then
        sel := 2
    else if idx2 = 0 then
        sel := 1;

    if not _activeObj(DSS, elem, elem2, sel) then
        Exit;
    DSS.SetSolutionAbort(FALSE);  // Reset for commands entered from outside
    if elem <> NIL then
        elem.ParsePropertyValue(idx1, val, [])
    else
        elem2.ParsePropertyValue(idx2, val, []);
end;
//------------------------------------------------------------------------------
procedure Set_Parameter(DSS: TDSSContext; const idx1: Integer; const idx2: Integer; const val: Double); overload;
var
    elem: TObj;
    elem2: TObj2;
    sel: Integer;
begin
    sel := 0;
    if idx1 = 0 then
        sel := 2
    else if idx2 = 0 then
        sel := 1;

    if not _activeObj(DSS, elem, elem2, sel) then
        Exit;
    DSS.SetSolutionAbort(FALSE);  // Reset for commands entered from outside
    if elem <> NIL then
        elem.SetDouble(idx1, val, [])
    else
        elem2.SetDouble(idx2, val, []);
end;
//------------------------------------------------------------------------------
procedure Set_Parameter(DSS: TDSSContext; const idx1: Integer; const idx2: Integer; const val: Integer); overload;
var
    elem: TObj;
    elem2: TObj2;
    sel: Integer;
begin
    sel := 0;
    if idx1 = 0 then
        sel := 2
    else if idx2 = 0 then
        sel := 1;

    if not _activeObj(DSS, elem, elem2, sel) then
        Exit;
    DSS.SetSolutionAbort(FALSE);  // Reset for commands entered from outside
    if elem <> NIL then
        elem.SetInteger(idx1, val, [])
    else
        elem2.SetInteger(idx2, val, []);
end;
//------------------------------------------------------------------------------
procedure Reclosers_Get_AllNames(var ResultPtr: PPAnsiChar; ResultCount: PAPISize); CDECL;
begin
    if InvalidCircuit(DSSPrime) then
    begin
        DefaultResult(ResultPtr, ResultCount);
        Exit;
    end;
    Generic_Get_AllNames(ResultPtr, ResultCount, DSSPrime.ActiveCircuit.Reclosers, False);
end;
//------------------------------------------------------------------------------
function Reclosers_Get_Count(): Integer; CDECL;
begin
    Result := 0;
    if InvalidCircuit(DSSPrime) then
        Exit;
    Result := DSSPrime.ActiveCircuit.Reclosers.Count;
end;
//------------------------------------------------------------------------------
function Reclosers_Get_First(): Integer; CDECL;
begin
    Result := 0;
    if InvalidCircuit(DSSPrime) then
        Exit;
    Result := Generic_CktElement_Get_First(DSSPrime, DSSPrime.ActiveCircuit.Reclosers);
end;
//------------------------------------------------------------------------------
function Reclosers_Get_Next(): Integer; CDECL;
begin
    Result := 0;
    if InvalidCircuit(DSSPrime) then
        Exit;
    Result := Generic_CktElement_Get_Next(DSSPrime, DSSPrime.ActiveCircuit.Reclosers);
end;
//------------------------------------------------------------------------------
function Reclosers_Get_Name(): PAnsiChar; CDECL;
var
    elem: TObj;
    elem2: TObj2;
begin
    Result := NIL;
    if not _activeObj(DSSPrime, elem, elem2, 0) then
        Exit;
    if elem <> NIL then
        Result := DSS_GetAsPAnsiChar(DSSPrime, elem.Name())
    else
        Result := DSS_GetAsPAnsiChar(DSSPrime, elem2.Name());
end;
//------------------------------------------------------------------------------
procedure Reclosers_Set_Name(const Value: PAnsiChar); CDECL;
// Set element active by name
begin
    if InvalidCircuit(DSSPrime) then
        Exit;
    if DSSPrime.RecloserClass.SetActive(Value) then
    begin
        DSSPrime.ActiveCircuit.SetActiveCktElement(DSSPrime.RecloserClass.ElementList.Active);
        DSSPrime.ActiveCircuit.Reclosers.Get(DSSPrime.RecloserClass.ActiveIndex());
    end
    else
    begin
        DoSimpleMsg(DSSPrime, 'Recloser "%s" not found in Active Circuit.', [Value], 77003);
    end;
end;
//------------------------------------------------------------------------------
function Reclosers_Get_MonitoredTerm(): Integer; CDECL;
begin
    Result := _reclosers_get_integer(DSSPrime, ord(TProp1.MonitoredTerm), ord(TProp2.MonitoredTerm));
end;
//------------------------------------------------------------------------------
procedure Reclosers_Set_MonitoredTerm(Value: Integer); CDECL;
begin
    Set_Parameter(DSSPrime, ord(TProp1.monitoredterm), ord(TProp2.monitoredterm), Value);
end;
//------------------------------------------------------------------------------
function Reclosers_Get_SwitchedObj(): PAnsiChar; CDECL;
var
    elem: TObj;
    elem2: TObj2;
begin
    Result := NIL;
    if not _activeObj(DSSPrime, elem, elem2, 0) then
        Exit;
    if (elem <> NIL) and (elem.controlledElement <> NIL) then
        Result := DSS_GetAsPAnsiChar(DSSPrime, DSSLowerCase(elem.controlledElement.FullName()))
    else if (elem2 <> NIL) and (elem2.controlledElement <> NIL) then
        Result := DSS_GetAsPAnsiChar(DSSPrime, DSSLowerCase(elem2.controlledElement.FullName()));
end;
//------------------------------------------------------------------------------
procedure Reclosers_Set_SwitchedObj(const Value: PAnsiChar); CDECL;
begin
    Set_Parameter(DSSPrime, ord(TProp1.SwitchedObj), ord(TProp2.SwitchedObj), Value);
end;
//------------------------------------------------------------------------------
function Reclosers_Get_MonitoredObj(): PAnsiChar; CDECL;
var
    elem: TObj;
    elem2: TObj2;
begin
    Result := NIL;
    if not _activeObj(DSSPrime, elem, elem2, 0) then
        Exit;
    if (elem <> NIL) and (elem.MonitoredElement <> NIL) then
        Result := DSS_GetAsPAnsiChar(DSSPrime, DSSLowerCase(elem.MonitoredElement.FullName()))
    else if (elem2 <> NIL) and (elem2.MonitoredElement <> NIL) then
        Result := DSS_GetAsPAnsiChar(DSSPrime, DSSLowerCase(elem2.MonitoredElement.FullName()));
end;
//------------------------------------------------------------------------------
function Reclosers_Get_SwitchedTerm(): Integer; CDECL;
begin
    Result := _reclosers_get_integer(DSSPrime, ord(TProp1.SwitchedTerm), ord(TProp2.SwitchedTerm));
end;
//------------------------------------------------------------------------------
procedure Reclosers_Set_MonitoredObj(const Value: PAnsiChar); CDECL;
begin
    Set_Parameter(DSSPrime, ord(TProp1.monitoredObj), ord(TProp2.monitoredObj), Value);
end;
//------------------------------------------------------------------------------
procedure Reclosers_Set_SwitchedTerm(Value: Integer); CDECL;
begin
    Set_Parameter(DSSPrime, ord(TProp1.SwitchedTerm), ord(TProp2.SwitchedTerm), Value);
end;
//------------------------------------------------------------------------------
function Reclosers_Get_NumFast(): Integer; CDECL;
begin
    Result := _reclosers_get_integer(DSSPrime, ord(TProp1.NumFast), ord(TProp2.NumFast));
end;
//------------------------------------------------------------------------------
procedure Reclosers_Get_RecloseIntervals(var ResultPtr: PDouble; ResultCount: PAPISize); CDECL;
// return reclose intervals in seconds
var
    Result: PDoubleArray0;
    elem: TObj;
    elem2: TObj2;
begin
    if not _activeObj(DSSPrime, elem, elem2, 0) then
    begin
        DefaultResult(ResultPtr, ResultCount, -1.0);
        Exit;
    end;
    
    if (elem <> NIL) then
    begin
        DSS_RecreateArray_PDouble(Result, ResultPtr, ResultCount, elem.NumReclose);
        Move(elem.RecloseIntervals[1], ResultPtr^, SizeOf(Double) * elem.NumReclose);
    end
    else if (elem2 <> NIL) then
    begin
        DSS_RecreateArray_PDouble(Result, ResultPtr, ResultCount, elem2.NumReclose);
        Move(elem2.RecloseIntervals[1], ResultPtr^, SizeOf(Double) * elem2.NumReclose);
    end;
end;

procedure Reclosers_Get_RecloseIntervals_GR(); CDECL;
// Same as Reclosers_Get_RecloseIntervals but uses global result (GR) pointers
begin
    Reclosers_Get_RecloseIntervals(DSSPrime.GR_DataPtr_PDouble, @DSSPrime.GR_Counts_PDouble[0])
end;

//------------------------------------------------------------------------------
function Reclosers_Get_Shots(): Integer; CDECL;
begin
    Result := _reclosers_get_integer(DSSPrime, ord(TProp1.Shots), ord(TProp2.Shots));
end;
//------------------------------------------------------------------------------
procedure Reclosers_Set_NumFast(Value: Integer); CDECL;
begin
    Set_Parameter(DSSPrime, ord(TProp1.numfast), ord(TProp2.numfast), Value);
end;
//------------------------------------------------------------------------------
procedure Reclosers_Set_Shots(Value: Integer); CDECL;
begin
    Set_Parameter(DSSPrime, ord(TProp1.shots), ord(TProp2.shots), Value);
end;
//------------------------------------------------------------------------------
function Reclosers_Get_PhaseTrip(): Double; CDECL;
begin
    Result := _reclosers_get_double(DSSPrime, ord(TProp1.PhaseTrip), 0);
end;
//------------------------------------------------------------------------------
procedure Reclosers_Set_PhaseTrip(Value: Double); CDECL;
begin
    Set_Parameter(DSSPrime, ord(TProp1.PhaseTrip), 0, Value);
end;
//------------------------------------------------------------------------------
function Reclosers_Get_GroundInst(): Double; CDECL;
begin
    Result := _reclosers_get_double(DSSPrime, ord(TProp1.GroundInst), ord(TProp2.GndInst));
end;
//------------------------------------------------------------------------------
function Reclosers_Get_GroundTrip(): Double; CDECL;
begin
    Result := _reclosers_get_double(DSSPrime, ord(TProp1.GroundTrip), 0);
end;
//------------------------------------------------------------------------------
function Reclosers_Get_PhaseInst(): Double; CDECL;
begin
    Result := _reclosers_get_double(DSSPrime, ord(TProp1.PhaseInst), ord(TProp2.PhInst));
end;
//------------------------------------------------------------------------------
procedure Reclosers_Set_GroundInst(Value: Double); CDECL;
begin
    Set_Parameter(DSSPrime, ord(TProp1.GroundInst), ord(TProp2.GndInst), Value);
end;
//------------------------------------------------------------------------------
procedure Reclosers_Set_GroundTrip(Value: Double); CDECL;
begin
    Set_Parameter(DSSPrime, ord(TProp1.GroundTrip), 0, Value);
end;
//------------------------------------------------------------------------------
procedure Reclosers_Set_PhaseInst(Value: Double); CDECL;
begin
    Set_Parameter(DSSPrime, ord(TProp1.PhaseInst), ord(TProp2.PhInst), Value);
end;
//------------------------------------------------------------------------------
procedure Reclosers_Close(); CDECL;
begin
    Set_Parameter(DSSPrime, ord(TProp1.Action), ord(TProp2.Action), 'close');
end;
//------------------------------------------------------------------------------
procedure Reclosers_Open(); CDECL;
begin
    Set_Parameter(DSSPrime, ord(TProp1.Action), ord(TProp2.Action), 'open');
end;
//------------------------------------------------------------------------------
function Reclosers_Get_idx(): Integer; CDECL;
begin
    Result := 0;
    if InvalidCircuit(DSSPrime) then
        Exit;
    Result := DSSPrime.ActiveCircuit.Reclosers.ActiveIndex
end;
//------------------------------------------------------------------------------
procedure Reclosers_Set_idx(Value: Integer); CDECL;
var
    pRecloser: TDSSCktElement;
begin
    if InvalidCircuit(DSSPrime) then
        Exit;
    pRecloser := DSSPrime.ActiveCircuit.Reclosers.Get(Value);
    if pRecloser = NIL then
    begin
        DoSimpleMsg(DSSPrime, 'Invalid %s index: "%d".', ['Recloser', Value], 656565);
        Exit;
    end;
    DSSPrime.ActiveCircuit.SetActiveCktElement(pRecloser);
end;
//------------------------------------------------------------------------------
procedure Reclosers_Reset(); CDECL;
var
    elem: TObj;
    elem2: TObj2;
begin
    if not _activeObj(DSSPrime, elem, elem2, 0) then
        Exit;
    if elem <> NIL then
        elem.Reset()
    else if elem2 <> NIL then
        elem2.Reset();
end;
//------------------------------------------------------------------------------
function Reclosers_Get_NormalState(): Integer; CDECL;
var
    elem: TObj;
    elem2: TObj2;
    i: Integer;
begin
    Result := 0;
    if not _activeObj(DSSPrime, elem, elem2, 0) then
        Exit;

    if elem <> NIL then
    begin
        Result := Ord(elem.NormalState);
        Exit;
    end;

    if elem2 <> NIL then
    begin
        for i := 2 to elem2.FNConds do
        begin
            if elem2.NormalStates[i] <> elem2.NormalStates[1] then
            begin
                DoSimpleMsg(DSSPrime, 'The normal per phase states are not uniform. Use the new API for this scenario.', 8981);
                Exit;
            end;
        end;
        Result := Ord(elem2.NormalStates[1]);
    end;
end;
//------------------------------------------------------------------------------
procedure Reclosers_Set_NormalState(Value: Integer); CDECL;
var
    elem: TObj;
    elem2: TObj2;
begin
    if not _activeObj(DSSPrime, elem, elem2, 0) then
        Exit;

    if (Value <> dssActionOpen) and (Value <> dssActionClose) then
    begin
        DoSimpleMsg(DSSPrime, 'Invalid Recloser normal state: "%d".', [Value], 656566);
        Exit;
    end;

    if elem <> NIL then
    begin
        if Value = dssActionOpen then //TODO: use the same enum
            elem.NormalState := CTRL_OPEN
        else if Value = dssActionClose then
            elem.NormalState := CTRL_CLOSE;
        
        elem.NormalStateSet := True;
        Exit;
    end;
    if elem2 <> NIL then
    begin
        elem2.SetInteger(ord(TProp2.Normal), Value, [TSetterFlag.Broadcast]);
    end;
end;
//------------------------------------------------------------------------------
function Reclosers_Get_State(): Integer; CDECL;
var
    elem: TObj;
    elem2: TObj2;
    i: Integer;
begin
    Result := 0;
    if not _activeObj(DSSPrime, elem, elem2, 0) then
        Exit;

    if elem <> NIL then
    begin
        Result := Ord(elem.PresentState());
        Exit;
    end;

    if elem2 <> NIL then
    begin
        for i := 2 to elem2.FNConds do
        begin
            if elem2.PresentStates[i] <> elem2.PresentStates[1] then
            begin
                DoSimpleMsg(DSSPrime, 'The current per phase states are not uniform. Use the new API for this scenario.', 8981);
                Exit;
            end;
        end;
        Result := Ord(elem2.PresentStates[1]);
    end;
end;
//------------------------------------------------------------------------------
procedure Reclosers_Set_State(Value: Integer); CDECL;
var
    elem: TObj;
    elem2: TObj2;
begin
    if not _activeObj(DSSPrime, elem, elem2, 0) then
        Exit;

    if (Value <> dssActionOpen) and (Value <> dssActionClose) then
    begin
        DoSimpleMsg(DSSPrime, 'Invalid Recloser state: "%d".', [Value], 656567);
        Exit;
    end;
    if elem <> NIL then
    begin
        if Value = dssActionOpen then
            elem.SetPresentState(CTRL_OPEN)
        else if Value = dssActionClose then
            elem.SetPresentState(CTRL_CLOSE);
        Exit;
    end;
    if elem2 <> NIL then
    begin
        elem2.SetInteger(ord(TProp2.State), Value, [TSetterFlag.Broadcast]);
    end;
end;
//------------------------------------------------------------------------------
function Reclosers_Get_Pointer(): Pointer; CDECL;
begin
    Result := NIL;
    if InvalidCircuit(DSSPrime) then
        Exit;
    Result := DSSPrime.ActiveCircuit.Reclosers.Active
end;
//------------------------------------------------------------------------------
function Reclosers_Get_GndFastPickup(): Double; CDECL;
begin
    Result := _reclosers_get_double(DSSPrime, 0, ord(TProp2.GndFastPickup));
end;
//------------------------------------------------------------------------------
function Reclosers_Get_GndSlowPickup(): Double; CDECL;
begin
    Result := _reclosers_get_double(DSSPrime, 0, ord(TProp2.GndSlowPickup));
end;
//------------------------------------------------------------------------------
function Reclosers_Get_InterruptingRating(): Double; CDECL;
begin
    Result := _reclosers_get_double(DSSPrime, 0, ord(TProp2.InterruptingRating));
end;
//------------------------------------------------------------------------------
function Reclosers_Get_PhFastPickup(): Double; CDECL;
begin
    Result := _reclosers_get_double(DSSPrime, 0, ord(TProp2.PhFastPickup));
end;
//------------------------------------------------------------------------------
function Reclosers_Get_PhSlowPickup(): Double; CDECL;
begin
    Result := _reclosers_get_double(DSSPrime, 0, ord(TProp2.PhSlowPickup));
end;
//------------------------------------------------------------------------------
function Reclosers_Get_RatedCurrent(): Double; CDECL;
begin
    Result := _reclosers_get_double(DSSPrime, 0, ord(TProp2.RatedCurrent), -1);
end;
//------------------------------------------------------------------------------
procedure Reclosers_Set_GndFastPickup(Value: Double); CDECL;
begin
    Set_Parameter(DSSPrime, 0, ord(TProp2.GndFastPickup), Value);
end;
//------------------------------------------------------------------------------
procedure Reclosers_Set_GndSlowPickup(Value: Double); CDECL;
begin
    Set_Parameter(DSSPrime, 0, ord(TProp2.GndSlowPickup), Value);
end;
//------------------------------------------------------------------------------
procedure Reclosers_Set_InterruptingRating(Value: Double); CDECL;
begin
    Set_Parameter(DSSPrime, 0, ord(TProp2.InterruptingRating), Value);
end;
//------------------------------------------------------------------------------
procedure Reclosers_Set_PhFastPickup(Value: Double); CDECL;
begin
    Set_Parameter(DSSPrime, 0, ord(TProp2.PhFastPickup), Value);
end;
//------------------------------------------------------------------------------
procedure Reclosers_Set_PhSlowPickup(Value: Double); CDECL;
begin
    Set_Parameter(DSSPrime, 0, ord(TProp2.PhSlowPickup), Value);
end;
//------------------------------------------------------------------------------
procedure Reclosers_Set_RatedCurrent(Value: Double); CDECL;
begin
    Set_Parameter(DSSPrime, 0, ord(TProp2.RatedCurrent), Value);
end;
//------------------------------------------------------------------------------
procedure Reclosers_Get_NormalStates(var ResultPtr: PPAnsiChar; ResultCount: PAPISize); CDECL;
var
    Result: PPAnsiCharArray0;
    elem: TObj;
    elem2: TObj2;
    i: Integer;
begin
    if not _activeObj(DSSPrime, elem, elem2, 2) then
    begin
        DefaultResult(ResultPtr, ResultCount, ''); // DDLL returns None, COM returns empty.
        Exit;
    end;

    elem2.SyncState(true);

    Result := DSS_RecreateArray_PPAnsiChar(ResultPtr, ResultCount, elem2.FNConds);
    for i := 1 to elem2.FNConds do
        if elem2.NormalStates[i] = CTRL_CLOSE then 
            Result[i - 1] := DSS_CopyStringAsPChar('closed') 
        else 
            Result[i - 1] := DSS_CopyStringAsPChar('open');

    // if not ResultCount[0] then
    //     DefaultResult(ResultPtr, ResultCount, 'None');
end;
//------------------------------------------------------------------------------
procedure Reclosers_Set_NormalStates(ValuePtr: PPAnsiChar; ValueCount: TAPISize); CDECL;
var
    Value: PPAnsiCharArray0;
    i: Integer;
    Count: Integer;
    elem: TObj;
    elem2: TObj2;
begin
    if not _activeObj(DSSPrime, elem, elem2, 2) then
        Exit;

    Value := PPAnsiCharArray0(ValuePtr);

    Count := ValueCount;
    if (Count <> elem2.FNConds) AND (DSS_CAPI_EXT_ERRORS) then
    begin
        DoSimpleMsg(DSSPrime, 
            'The number of states provided (%d) does not match the number of phases (%d).', 
                [ValueCount, elem2.FNConds],
            97897
        );
        Exit;
    end;
        
    if Count > elem2.FNConds then
        Count := elem2.FNConds;

    for i := 1 to Count Do 
    begin
        if Length(Value[i - 1]) > 0 then
            case AnsiLowerCase(Value[i - 1])[1] of
                'o': elem2.NormalStates[i] := CTRL_OPEN;
                'c': elem2.NormalStates[i] := CTRL_CLOSE;
            end;
    end;
    elem2.NormalStateSet := True;
end;
//------------------------------------------------------------------------------
procedure Reclosers_Get_States(var ResultPtr: PPAnsiChar; ResultCount: PAPISize); CDECL;
var
    Result: PPAnsiCharArray0;
    elem: TObj;
    elem2: TObj2;
    i: Integer;
begin
    if not _activeObj(DSSPrime, elem, elem2, 2) then
    begin
        DefaultResult(ResultPtr, ResultCount, ''); // DDLL returns None, COM returns empty.
        Exit;
    end;

    elem2.SyncState(true);

    Result := DSS_RecreateArray_PPAnsiChar(ResultPtr, ResultCount, elem2.FNConds);
    for i := 1 to elem2.FNConds do
        if elem2.PresentStates[i] = CTRL_CLOSE then 
            Result[i - 1] := DSS_CopyStringAsPChar('closed') 
        else 
            Result[i - 1] := DSS_CopyStringAsPChar('open');

    // if not ResultCount[0] then
    //     DefaultResult(ResultPtr, ResultCount, 'None');
end;
//------------------------------------------------------------------------------
procedure Reclosers_Set_States(ValuePtr: PPAnsiChar; ValueCount: TAPISize); CDECL;
var
    Value: PPAnsiCharArray0;
    i: Integer;
    Count: Integer;
    elem: TObj;
    elem2: TObj2;
begin
    if (not _activeObj(DSSPrime, elem, elem2, 2)) then
        Exit;

    if (elem2.controlledElement = NIL) then
        Exit;

    Value := PPAnsiCharArray0(ValuePtr);

    Count := ValueCount;
    if (Count <> elem2.FNConds) AND (DSS_CAPI_EXT_ERRORS) then
    begin
        DoSimpleMsg(DSSPrime, 
            'The number of states provided (%d) does not match the number of phases (%d).', 
                [ValueCount, elem2.FNConds],
            97896
        );
        Exit;
    end;
        
    if Count > elem2.FNConds then
        Count := elem2.FNConds;

    for i := 1 to Count Do 
    begin
        if Length(Value[i - 1]) > 0 then
            case AnsiLowerCase(Value[i - 1])[1] of
                'o': elem2.PresentStates[i] := CTRL_OPEN;
                'c': elem2.PresentStates[i] := CTRL_CLOSE;
            end;
    end;
    elem2.SyncState();
end;
//------------------------------------------------------------------------------
end.
