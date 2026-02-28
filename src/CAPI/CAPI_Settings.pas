unit CAPI_Settings;

interface

uses
    CAPI_Utils,
    CAPI_Types;

function Settings_Get_AllowDuplicates(): TAPIBoolean; CDECL;
function Settings_Get_AutoBusList(): PAnsiChar; CDECL;
function Settings_Get_CktModel(): Integer; CDECL;
function Settings_Get_EmergVmaxpu(): Double; CDECL;
function Settings_Get_EmergVminpu(): Double; CDECL;
function Settings_Get_NormVmaxpu(): Double; CDECL;
function Settings_Get_NormVminpu(): Double; CDECL;
function Settings_Get_ZoneLock(): TAPIBoolean; CDECL;
procedure Settings_Set_AllocationFactors(Value: Double); CDECL;
procedure Settings_Set_AllowDuplicates(Value: TAPIBoolean); CDECL;
procedure Settings_Set_AutoBusList(const Value: PAnsiChar); CDECL;
procedure Settings_Set_CktModel(Value: Integer); CDECL;
procedure Settings_Set_EmergVmaxpu(Value: Double); CDECL;
procedure Settings_Set_EmergVminpu(Value: Double); CDECL;
procedure Settings_Set_NormVmaxpu(Value: Double); CDECL;
procedure Settings_Set_NormVminpu(Value: Double); CDECL;
procedure Settings_Set_ZoneLock(Value: TAPIBoolean); CDECL;
procedure Settings_Get_LossRegs(var ResultPtr: PInteger; ResultCount: PAPISize); CDECL;
procedure Settings_Get_LossRegs_GR(); CDECL;
function Settings_Get_LossWeight(): Double; CDECL;
function Settings_Get_Trapezoidal(): TAPIBoolean; CDECL;
procedure Settings_Get_UEregs(var ResultPtr: PInteger; ResultCount: PAPISize); CDECL;
procedure Settings_Get_UEregs_GR(); CDECL;
function Settings_Get_UEweight(): Double; CDECL;
procedure Settings_Set_LossRegs(ValuePtr: PInteger; ValueCount: TAPISize); CDECL;
procedure Settings_Set_LossWeight(Value: Double); CDECL;
procedure Settings_Set_Trapezoidal(Value: TAPIBoolean); CDECL;
procedure Settings_Set_UEregs(ValuePtr: PInteger; ValueCount: TAPISize); CDECL;
procedure Settings_Set_UEweight(Value: Double); CDECL;
function Settings_Get_ControlTrace(): TAPIBoolean; CDECL;
procedure Settings_Get_VoltageBases(var ResultPtr: PDouble; ResultCount: PAPISize); CDECL;
procedure Settings_Get_VoltageBases_GR(); CDECL;
procedure Settings_Set_ControlTrace(Value: TAPIBoolean); CDECL;
procedure Settings_Set_VoltageBases(ValuePtr: PDouble; ValueCount: TAPISize); CDECL;
function Settings_Get_PriceCurve(): PAnsiChar; CDECL;
function Settings_Get_PriceSignal(): Double; CDECL;
procedure Settings_Set_PriceCurve(const Value: PAnsiChar); CDECL;
procedure Settings_Set_PriceSignal(Value: Double); CDECL;

// API extensions
function Settings_Get_LoadsTerminalCheck(): TAPIBoolean; CDECL;
procedure Settings_Set_LoadsTerminalCheck(Value: TAPIBoolean); CDECL;
procedure Settings_Set_IterateDisabled(Value: Integer); CDECL;
function Settings_Get_IterateDisabled(): Integer; CDECL;
procedure Settings_SetPropertyNameStyle(style: Integer); CDECL;
procedure Settings_Set_SkipFileRegExp(const Value: PAnsiChar); CDECL;
function Settings_Get_SkipFileRegExp(): PAnsiChar; CDECL;
procedure Settings_Set_SkipCommands(ValuePtr: PPAnsiChar; ValueCount: TAPISize); CDECL;
procedure Settings_Get_SkipCommands(var ResultPtr: PPAnsiChar; ResultCount: PAPISize); CDECL;
function Settings_Get_Flag(flag: Integer): TAPIBoolean; CDECL;
procedure Settings_Set_Flag(flag: Integer; Value: TAPIBoolean); CDECL;


implementation

uses
    CAPI_Constants,
    DSSGlobals,
    ExecHelper,
    Executive,
    DSSClass,
    DSSHelper,
    HashList,
    SysUtils,
    RegExpr;

function Settings_Get_AllowDuplicates(): TAPIBoolean; CDECL;
begin
    Result := FALSE;
    if InvalidCircuit(DSSPrime) then
        Exit;
    Result := DSSPrime.ActiveCircuit.DuplicatesAllowed
end;
//------------------------------------------------------------------------------
function Settings_Get_AutoBusList(): PAnsiChar; CDECL;
var
    i: Integer;
    AutoAddBusList: TBusHashListType;
begin
    Result := NIL;
    if InvalidCircuit(DSSPrime) then
        Exit;

    DSSPrime.GlobalResult := '';
    AutoAddBusList := DSSPrime.ActiveCircuit.AutoAddBusList;
    for i := 1 to AutoAddBusList.Count do
        AppendGlobalResult(DSSPrime, AutoAddBusList.NameOfIndex(i));
    Result := DSS_GetAsPAnsiChar(DSSPrime, DSSPrime.GlobalResult);
end;
//------------------------------------------------------------------------------
function Settings_Get_CktModel(): Integer; CDECL;
begin
    Result := 0;
    if InvalidCircuit(DSSPrime) then
        Exit;

    if DSSPrime.ActiveCircuit.PositiveSequence then
        Result := dssPositiveSeq
    else
        Result := dssMultiPhase;
end;
//------------------------------------------------------------------------------
function Settings_Get_EmergVmaxpu(): Double; CDECL;
begin
    Result := 0.0;
    if InvalidCircuit(DSSPrime) then
        Exit;
    Result := DSSPrime.ActiveCircuit.EmergMaxVolts
end;
//------------------------------------------------------------------------------
function Settings_Get_EmergVminpu(): Double; CDECL;
begin
    Result := 0.0;
    if InvalidCircuit(DSSPrime) then
        Exit;
    Result := DSSPrime.ActiveCircuit.EmergMinVolts
end;
//------------------------------------------------------------------------------
function Settings_Get_NormVmaxpu(): Double; CDECL;
begin
    Result := 0.0;
    if InvalidCircuit(DSSPrime) then
        Exit;
    Result := DSSPrime.ActiveCircuit.NormalMaxVolts
end;
//------------------------------------------------------------------------------
function Settings_Get_NormVminpu(): Double; CDECL;
begin
    Result := 0.0;
    if InvalidCircuit(DSSPrime) then
        Exit;
    Result := DSSPrime.ActiveCircuit.NormalMinVolts
end;
//------------------------------------------------------------------------------
function Settings_Get_ZoneLock(): TAPIBoolean; CDECL;
begin
    Result := FALSE;
    if InvalidCircuit(DSSPrime) then
        Exit;
    Result := DSSPrime.ActiveCircuit.ZonesLocked;
end;
//------------------------------------------------------------------------------
procedure Settings_Set_AllocationFactors(Value: Double); CDECL;
begin
    if InvalidCircuit(DSSPrime) then
        Exit;
    DSSPrime.DSSExecutive.DoSetAllocationFactors(Value);
end;
//------------------------------------------------------------------------------
procedure Settings_Set_AllowDuplicates(Value: TAPIBoolean); CDECL;
begin
    if InvalidCircuit(DSSPrime) then
        Exit;
    DSSPrime.ActiveCircuit.DuplicatesAllowed := Value;
end;
//------------------------------------------------------------------------------
procedure Settings_Set_AutoBusList(const Value: PAnsiChar); CDECL;
begin
    if InvalidCircuit(DSSPrime) then
        Exit;
    DSSPrime.DSSExecutive.DoAutoAddBusList(Value);
end;
//------------------------------------------------------------------------------
procedure Settings_Set_CktModel(Value: Integer); CDECL;
begin
    if InvalidCircuit(DSSPrime) then
        Exit;

    DSSPrime.ActiveCircuit.PositiveSequence := (Value = dssPositiveSeq);
end;
//------------------------------------------------------------------------------
procedure Settings_Set_EmergVmaxpu(Value: Double); CDECL;
begin
    if InvalidCircuit(DSSPrime) then
        Exit;
    DSSPrime.ActiveCircuit.EmergMaxVolts := Value;
end;
//------------------------------------------------------------------------------
procedure Settings_Set_EmergVminpu(Value: Double); CDECL;
begin
    if InvalidCircuit(DSSPrime) then
        Exit;
    DSSPrime.ActiveCircuit.EmergMinVolts := Value;
end;
//------------------------------------------------------------------------------
procedure Settings_Set_NormVmaxpu(Value: Double); CDECL;
begin
    if InvalidCircuit(DSSPrime) then
        Exit;
    DSSPrime.ActiveCircuit.NormalMaxVolts := Value;
end;
//------------------------------------------------------------------------------
procedure Settings_Set_NormVminpu(Value: Double); CDECL;
begin
    if InvalidCircuit(DSSPrime) then
        Exit;
    DSSPrime.ActiveCircuit.NormalMinVolts := Value;
end;
//------------------------------------------------------------------------------
procedure Settings_Set_ZoneLock(Value: TAPIBoolean); CDECL;
begin
    if InvalidCircuit(DSSPrime) then
        Exit;
    DSSPrime.ActiveCircuit.ZonesLocked := Value;
end;
//------------------------------------------------------------------------------
procedure Settings_Get_LossRegs(var ResultPtr: PInteger; ResultCount: PAPISize); CDECL;
begin
    if InvalidCircuit(DSSPrime) then
    begin
        DefaultResult(ResultPtr, ResultCount);
        Exit;
    end;
    DSS_RecreateArray_PInteger(ResultPtr, ResultCount, Length(DSSPrime.ActiveCircuit.LossRegs));
    Move(DSSPrime.ActiveCircuit.LossRegs[0], ResultPtr^, Length(DSSPrime.ActiveCircuit.LossRegs) * SizeOf(Integer));
end;

procedure Settings_Get_LossRegs_GR(); CDECL;
// Same as Settings_Get_LossRegs but uses global result (GR) pointers
begin
    Settings_Get_LossRegs(DSSPrime.GR_DataPtr_PInteger, @DSSPrime.GR_Counts_PInteger[0])
end;

//------------------------------------------------------------------------------
function Settings_Get_LossWeight(): Double; CDECL;
begin
    Result := 0.0;
    if InvalidCircuit(DSSPrime) then
        Exit;
    Result := DSSPrime.ActiveCircuit.LossWeight;
end;
//------------------------------------------------------------------------------
function Settings_Get_Trapezoidal(): TAPIBoolean; CDECL;
begin
    Result := FALSE;
    if InvalidCircuit(DSSPrime) then
        Exit;

    Result := DSSPrime.ActiveCircuit.TrapezoidalIntegration;
end;
//------------------------------------------------------------------------------
procedure Settings_Get_UEregs(var ResultPtr: PInteger; ResultCount: PAPISize); CDECL;
begin
    if InvalidCircuit(DSSPrime) then
    begin
        DefaultResult(ResultPtr, ResultCount);
        Exit;
    end;
    DSS_RecreateArray_PInteger(ResultPtr, ResultCount, Length(DSSPrime.ActiveCircuit.UERegs));
    Move(DSSPrime.ActiveCircuit.UERegs[0], ResultPtr^, Length(DSSPrime.ActiveCircuit.UERegs) * SizeOf(Integer));
end;

procedure Settings_Get_UEregs_GR(); CDECL;
// Same as Settings_Get_UEregs but uses global result (GR) pointers
begin
    Settings_Get_UEregs(DSSPrime.GR_DataPtr_PInteger, @DSSPrime.GR_Counts_PInteger[0])
end;

//------------------------------------------------------------------------------
function Settings_Get_UEweight(): Double; CDECL;
begin
    Result := 0.0;
    if InvalidCircuit(DSSPrime) then
        Exit;
    Result := DSSPrime.ActiveCircuit.UEWeight
end;
//------------------------------------------------------------------------------
procedure Settings_Set_LossRegs(ValuePtr: PInteger; ValueCount: TAPISize); CDECL;
begin
    if InvalidCircuit(DSSPrime) then
        Exit;
    SetLength(DSSPrime.ActiveCircuit.LossRegs, ValueCount);
    Move(ValuePtr^, DSSPrime.ActiveCircuit.LossRegs[0], ValueCount * SizeOf(Integer));
end;
//------------------------------------------------------------------------------
procedure Settings_Set_LossWeight(Value: Double); CDECL;
begin
    if InvalidCircuit(DSSPrime) then
        Exit;
    DSSPrime.ActiveCircuit.LossWeight := Value
end;
//------------------------------------------------------------------------------
procedure Settings_Set_Trapezoidal(Value: TAPIBoolean); CDECL;
begin
    if InvalidCircuit(DSSPrime) then
        Exit;
    DSSPrime.ActiveCircuit.TrapezoidalIntegration := Value
end;
//------------------------------------------------------------------------------
procedure Settings_Set_UEregs(ValuePtr: PInteger; ValueCount: TAPISize); CDECL;
begin
    if InvalidCircuit(DSSPrime) then
        Exit;
    SetLength(DSSPrime.ActiveCircuit.UERegs, ValueCount);
    Move(ValuePtr^, DSSPrime.ActiveCircuit.UERegs[0], ValueCount * SizeOf(Integer));
end;
//------------------------------------------------------------------------------
procedure Settings_Set_UEweight(Value: Double); CDECL;
begin
    if InvalidCircuit(DSSPrime) then
        Exit;
    DSSPrime.ActiveCircuit.UEWeight := Value
end;
//------------------------------------------------------------------------------
function Settings_Get_ControlTrace(): TAPIBoolean; CDECL;
begin
    Result := FALSE;
    if InvalidCircuit(DSSPrime) then
        Exit;
    Result := DSSPrime.ActiveCircuit.ControlQueue.TraceLog;
end;
//------------------------------------------------------------------------------
procedure Settings_Get_VoltageBases(var ResultPtr: PDouble; ResultCount: PAPISize); CDECL;
begin
    if InvalidCircuit(DSSPrime) then
    begin
        DefaultResult(ResultPtr, ResultCount);
        Exit;
    end;

    DSS_RecreateArray_PDouble(ResultPtr, ResultCount, Length(DSSPrime.ActiveCircuit.LegalVoltageBases));
    Move(DSSPrime.ActiveCircuit.LegalVoltageBases[0], ResultPtr^, Length(DSSPrime.ActiveCircuit.LegalVoltageBases) * SizeOf(Double));
end;

procedure Settings_Get_VoltageBases_GR(); CDECL;
// Same as Settings_Get_VoltageBases but uses global result (GR) pointers
begin
    Settings_Get_VoltageBases(DSSPrime.GR_DataPtr_PDouble, @DSSPrime.GR_Counts_PDouble[0])
end;

//------------------------------------------------------------------------------
procedure Settings_Set_ControlTrace(Value: TAPIBoolean); CDECL;
begin
    if InvalidCircuit(DSSPrime) then
        Exit;
    DSSPrime.ActiveCircuit.ControlQueue.SetTraceLog(Value);
end;
//------------------------------------------------------------------------------
procedure Settings_Set_VoltageBases(ValuePtr: PDouble; ValueCount: TAPISize); CDECL;
begin
    if InvalidCircuit(DSSPrime) then
        Exit;
        
    SetLength(DSSPrime.ActiveCircuit.LegalVoltageBases, ValueCount);
    Move(ValuePtr^, DSSPrime.ActiveCircuit.LegalVoltageBases[0], ValueCount * SizeOf(Double));
end;
//------------------------------------------------------------------------------
function Settings_Get_PriceCurve(): PAnsiChar; CDECL;
begin
    Result := NIL;
    if InvalidCircuit(DSSPrime) then
        Exit;
    if DSSPrime.ActiveCircuit.PriceCurveObj <> NIL then
        Result := DSS_GetAsPAnsiChar(DSSPrime, DSSPrime.ActiveCircuit.PriceCurveObj.Name())
    else
        Result := DSS_GetAsPAnsiChar(DSSPrime, '');
end;
//------------------------------------------------------------------------------
function Settings_Get_PriceSignal(): Double; CDECL;
begin
    Result := 0.0;
    if InvalidCircuit(DSSPrime) then
        Exit;
    Result := DSSPrime.ActiveCircuit.Pricesignal
end;
//------------------------------------------------------------------------------
procedure Settings_Set_PriceCurve(const Value: PAnsiChar); CDECL;
var
    sValue: String;
begin
    if InvalidCircuit(DSSPrime) then
        Exit;
    sValue := Value;
    DSSPrime.ActiveCircuit.PriceCurveObj := DSSPrime.LoadShapeClass.Find(sValue);
    if DSSPrime.ActiveCircuit.PriceCurveObj = NIL then
        DoSimpleMsg(DSSPrime, 'Price Curve: "%s" not found.', [sValue], 5006);
end;
//------------------------------------------------------------------------------
procedure Settings_Set_PriceSignal(Value: Double); CDECL;
begin
    if InvalidCircuit(DSSPrime) then
        Exit;
    DSSPrime.ActiveCircuit.PriceSignal := Value;
end;
//------------------------------------------------------------------------------
function Settings_Get_LoadsTerminalCheck(): TAPIBoolean; CDECL;
begin
    Result := DSS_CAPI_LOADS_TERMINAL_CHECK;
end;
//------------------------------------------------------------------------------
procedure Settings_Set_LoadsTerminalCheck(Value: TAPIBoolean); CDECL;
begin
    DSS_CAPI_LOADS_TERMINAL_CHECK := Value;
end;
//------------------------------------------------------------------------------
procedure Settings_Set_IterateDisabled(Value: Integer); CDECL;
begin
    DSS_CAPI_ITERATE_DISABLED := Value;
end;
//------------------------------------------------------------------------------
function Settings_Get_IterateDisabled(): Integer; CDECL;
begin
    Result := DSS_CAPI_ITERATE_DISABLED;
end;
//------------------------------------------------------------------------------
procedure Settings_SetPropertyNameStyle(style: Integer); CDECL;
begin
    if (style < Ord(Low(TDSSPropertyNameStyle))) or (style > Ord(High(TDSSPropertyNameStyle))) then
        style := 0;

    DSSPrime.SetPropertyNameStyle(TDSSPropertyNameStyle(style));
end;
//------------------------------------------------------------------------------
procedure Settings_Set_SkipFileRegExp(const Value: PAnsiChar); CDECL;
begin
    FreeAndNil(DSSPrime.skipFileRegExp);
    if (Value = NIL) or (Value^ = #0) then
        Exit;
    DSSPrime.skipFileRegExp := TRegExpr.Create();
    DSSPrime.skipFileRegExp.ModifierI := True;
    DSSPrime.skipFileRegExp.Expression:= Value;
end;
//------------------------------------------------------------------------------
function Settings_Get_SkipFileRegExp(): PAnsiChar; CDECL;
begin
    if DSSPrime.skipFileRegExp = NIL then
        Result := NIL
    else
        Result := PChar(DSSPrime.skipFileRegExp.Expression);
end;
//------------------------------------------------------------------------------
procedure Settings_Set_SkipCommands(ValuePtr: PPAnsiChar; ValueCount: TAPISize); CDECL;
var
    i, c: Integer;
    s: String;
begin
    for i := 1 to High(DSSPrime.commandFlags) do
    begin
        Exclude(DSSPrime.commandFlags[i], DSSCommandFlag.Skip);
    end;
    for i := 1 to ValueCount do
    begin
        c := DSSPrime.DSSExecutive.CommandList.GetCommand(ValuePtr^);
        if (c <= 0) or (c > High(DSSPrime.commandFlags)) then
        begin
            DoSimpleMsg(DSSPrime, 'Unknown command "%s".', [String(ValuePtr^)], 20260201);
            Exit;
        end;
        inc(ValuePtr^);
        Include(DSSPrime.commandFlags[c], DSSCommandFlag.Skip);
    end;
end;
//------------------------------------------------------------------------------
procedure Settings_Get_SkipCommands(var ResultPtr: PPAnsiChar; ResultCount: PAPISize); CDECL;
var
    i, n: Integer;
    Result: PPAnsiCharArray0;
begin
    n := 0;
    for i := 1 to High(DSSPrime.commandFlags) do
    begin
        if DSSCommandFlag.Skip in DSSPrime.commandFlags[i] then
        begin
            inc(n);
        end;
    end;

    Result := DSS_RecreateArray_PPAnsiChar(ResultPtr, ResultCount, n);
    n := 0;

    for i := 1 to High(DSSPrime.commandFlags) do
    begin
        if DSSCommandFlag.Skip in DSSPrime.commandFlags[i] then
        begin
            Result[n] := DSS_CopyStringAsPChar(DSSPrime.DSSExecutive.ExecCommand[i - 1]);
            inc(n);
        end;
    end;
end;
//------------------------------------------------------------------------------
function Settings_Get_Flag(flag: Integer): TAPIBoolean; CDECL;
begin
    case flag of
        ord(DSSSettings.PreserveCase):
        begin
            Result := DSS_CAPI_PRESERVE_CASE;
            Exit;
        end
    end;
    Result := false;
    DoSimpleMsg(DSSPrime, 'Unknown settings flag (%d).', [flag], 250521);
end;
//------------------------------------------------------------------------------
function noOpStr(const s: string): string;
begin
    Result := s;
end;

procedure Settings_Set_Flag(flag: Integer; Value: TAPIBoolean); CDECL;
begin
    case flag of
        ord(DSSSettings.PreserveCase):
        begin
            DSS_CAPI_PRESERVE_CASE := Value;
            if Value then
            begin
                DSSUpperCase := noOpStr;
                DSSLowerCase := noOpStr;
            end
            else
            begin
                DSSUpperCase := AnsiUpperCase;
                DSSLowerCase := AnsiLowerCase;
            end;
            Exit;
        end
    end;
    DoSimpleMsg(DSSPrime, 'Unknown settings flag (%d).', [flag], 250522);
end;
//------------------------------------------------------------------------------
end.
