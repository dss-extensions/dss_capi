// SPDX-FileCopyrightText: (C) 2024-2026 Paulo Meira & contributors to DSS-Extensions
// SPDX-License-Identifier: LGPL-3.0-or-later
// 
// COM_Reclosers.cpp : Implementation of CReclosers

#include "COM_pch.h"
#include "COM_Reclosers.h"


STDMETHODIMP CReclosers::InterfaceSupportsErrorInfo(REFIID riid)
{
    static const IID* const arr[] = 
    {
        &IID_IReclosers
    };

    for (int i = 0; i < sizeof(arr) / sizeof(arr[0]); i++)
    {
        if (InlineIsEqualGUID(*arr[i], riid))
        {
            return S_OK;
        }
    }
    return S_FALSE;
}

STDMETHODIMP CReclosers::get_AllNames(VARIANT* Value)
{
    if (Value == nullptr)
    {
        return E_POINTER;
    }
    return AltDSS_COM_GetStrs(dss_capi.Reclosers_Get_AllNames, Value);
}

STDMETHODIMP CReclosers::get_Count(long* Value)
{
    if (Value == nullptr)
    {
        return E_POINTER;
    }
    *Value = dss_capi.Reclosers_Get_Count(dss_capi_ctx);
    return AltDSS_COM_CheckError();
}

STDMETHODIMP CReclosers::get_First(long* Value)
{
    if (Value == nullptr)
    {
        return E_POINTER;
    }
    *Value = dss_capi.Reclosers_Get_First(dss_capi_ctx);
    return AltDSS_COM_CheckError();
}

STDMETHODIMP CReclosers::get_Next(long* Value)
{
    if (Value == nullptr)
    {
        return E_POINTER;
    }
    *Value = dss_capi.Reclosers_Get_Next(dss_capi_ctx);
    return AltDSS_COM_CheckError();
}

STDMETHODIMP CReclosers::get_Name(BSTR* Value)
{
    if (Value == nullptr)
    {
        return E_POINTER;
    }
    *Value = CComBSTR(dss_capi.Reclosers_Get_Name(dss_capi_ctx)).Detach();
    return AltDSS_COM_CheckError();
}

STDMETHODIMP CReclosers::put_Name(BSTR Value)
{
    dss_capi.Reclosers_Set_Name(dss_capi_ctx, AltDSS_COM_CString(Value));
    return AltDSS_COM_CheckError();
}

STDMETHODIMP CReclosers::get_MonitoredObj(BSTR* Value)
{
    if (Value == nullptr)
    {
        return E_POINTER;
    }
    *Value = CComBSTR(dss_capi.Reclosers_Get_MonitoredObj(dss_capi_ctx)).Detach();
    return AltDSS_COM_CheckError();
}

STDMETHODIMP CReclosers::put_MonitoredObj(BSTR Value)
{
    dss_capi.Reclosers_Set_MonitoredObj(dss_capi_ctx, AltDSS_COM_CString(Value));
    return AltDSS_COM_CheckError();
}

STDMETHODIMP CReclosers::get_MonitoredTerm(long* Value)
{
    if (Value == nullptr)
    {
        return E_POINTER;
    }
    *Value = dss_capi.Reclosers_Get_MonitoredTerm(dss_capi_ctx);
    return AltDSS_COM_CheckError();
}

STDMETHODIMP CReclosers::put_MonitoredTerm(long Value)
{
    dss_capi.Reclosers_Set_MonitoredTerm(dss_capi_ctx, static_cast<int32_t>(Value));
    return AltDSS_COM_CheckError();
}

STDMETHODIMP CReclosers::get_SwitchedObj(BSTR* Value)
{
    if (Value == nullptr)
    {
        return E_POINTER;
    }
    *Value = CComBSTR(dss_capi.Reclosers_Get_SwitchedObj(dss_capi_ctx)).Detach();
    return AltDSS_COM_CheckError();
}

STDMETHODIMP CReclosers::put_SwitchedObj(BSTR Value)
{
    dss_capi.Reclosers_Set_SwitchedObj(dss_capi_ctx, AltDSS_COM_CString(Value));
    return AltDSS_COM_CheckError();
}

STDMETHODIMP CReclosers::get_SwitchedTerm(long* Value)
{
    if (Value == nullptr)
    {
        return E_POINTER;
    }
    *Value = dss_capi.Reclosers_Get_SwitchedTerm(dss_capi_ctx);
    return AltDSS_COM_CheckError();
}

STDMETHODIMP CReclosers::put_SwitchedTerm(long Value)
{
    dss_capi.Reclosers_Set_SwitchedTerm(dss_capi_ctx, static_cast<int32_t>(Value));
    return AltDSS_COM_CheckError();
}

STDMETHODIMP CReclosers::get_NumFast(long* Value)
{
    if (Value == nullptr)
    {
        return E_POINTER;
    }
    *Value = dss_capi.Reclosers_Get_NumFast(dss_capi_ctx);
    return AltDSS_COM_CheckError();
}

STDMETHODIMP CReclosers::put_NumFast(long Value)
{
    dss_capi.Reclosers_Set_NumFast(dss_capi_ctx, static_cast<int32_t>(Value));
    return AltDSS_COM_CheckError();
}

STDMETHODIMP CReclosers::get_Shots(long* Value)
{
    if (Value == nullptr)
    {
        return E_POINTER;
    }
    *Value = dss_capi.Reclosers_Get_Shots(dss_capi_ctx);
    return AltDSS_COM_CheckError();
}

STDMETHODIMP CReclosers::put_Shots(long Value)
{
    dss_capi.Reclosers_Set_Shots(dss_capi_ctx, static_cast<int32_t>(Value));
    return AltDSS_COM_CheckError();
}

STDMETHODIMP CReclosers::get_RecloseIntervals(VARIANT* Value)
{
    if (Value == nullptr)
    {
        return E_POINTER;
    }
    return AltDSS_COM_GetDoubles(dss_capi.Reclosers_Get_RecloseIntervals_GR, Value);
}

STDMETHODIMP CReclosers::get_PhFastPickup(double* Value)
{
    if (Value == nullptr)
    {
        return E_POINTER;
    }
    *Value = dss_capi.Reclosers_Get_PhFastPickup(dss_capi_ctx);
    return AltDSS_COM_CheckError();
}

STDMETHODIMP CReclosers::put_PhFastPickup(double Value)
{
    dss_capi.Reclosers_Set_PhFastPickup(dss_capi_ctx, Value);
    return AltDSS_COM_CheckError();
}

STDMETHODIMP CReclosers::get_PhInst(double* Value)
{
    if (Value == nullptr)
    {
        return E_POINTER;
    }
    *Value = dss_capi.Reclosers_Get_PhaseInst(dss_capi_ctx);
    return AltDSS_COM_CheckError();
}

STDMETHODIMP CReclosers::put_PhInst(double Value)
{
    dss_capi.Reclosers_Set_PhaseInst(dss_capi_ctx, Value);
    return AltDSS_COM_CheckError();
}

STDMETHODIMP CReclosers::get_GndFastPickup(double* Value)
{
    if (Value == nullptr)
    {
        return E_POINTER;
    }
    *Value = dss_capi.Reclosers_Get_GndFastPickup(dss_capi_ctx);
    return AltDSS_COM_CheckError();
}

STDMETHODIMP CReclosers::put_GndFastPickup(double Value)
{
    dss_capi.Reclosers_Set_GndFastPickup(dss_capi_ctx, Value);
    return AltDSS_COM_CheckError();
}

STDMETHODIMP CReclosers::get_GndInst(double* Value)
{
    if (Value == nullptr)
    {
        return E_POINTER;
    }
    *Value = dss_capi.Reclosers_Get_GroundInst(dss_capi_ctx);
    return AltDSS_COM_CheckError();
}

STDMETHODIMP CReclosers::put_GndInst(double Value)
{
    dss_capi.Reclosers_Set_GroundInst(dss_capi_ctx, Value);
    return AltDSS_COM_CheckError();
}

STDMETHODIMP CReclosers::Open()
{
    dss_capi.Reclosers_Open(dss_capi_ctx);
    return AltDSS_COM_CheckError();
}

STDMETHODIMP CReclosers::Close()
{
    dss_capi.Reclosers_Close(dss_capi_ctx);
    return AltDSS_COM_CheckError();
}

STDMETHODIMP CReclosers::get_idx(long* Value)
{
    if (Value == nullptr)
    {
        return E_POINTER;
    }
    *Value = dss_capi.Reclosers_Get_idx(dss_capi_ctx);
    return AltDSS_COM_CheckError();
}

STDMETHODIMP CReclosers::put_idx(long Value)
{
    dss_capi.Reclosers_Set_idx(dss_capi_ctx, static_cast<int32_t>(Value));
    return AltDSS_COM_CheckError();
}

STDMETHODIMP CReclosers::Reset()
{
    dss_capi.Reclosers_Reset(dss_capi_ctx);
    return AltDSS_COM_CheckError();
}

STDMETHODIMP CReclosers::get_NormalState(VARIANT* Value)
{
    if (Value == nullptr)
    {
        return E_POINTER;
    }
    if (dss_capi.DSS_Get_APILevel(dss_capi_ctx) < 20260130)
    {
        ::VariantClear(Value);
        Value->vt = VT_I4;
        Value->lVal = dss_capi.Reclosers_Get_NormalState(dss_capi_ctx);
        return AltDSS_COM_CheckError();        
    }
    return AltDSS_COM_GetStrs(dss_capi.Reclosers_Get_NormalStates, Value);
}

STDMETHODIMP CReclosers::put_NormalState(VARIANT Value)
{
    int32_t intValue;
    if (AltDSS_COM_VarInt_CtrlAction(&Value, &intValue))
    {
        dss_capi.Reclosers_Set_NormalState(dss_capi_ctx, intValue);
        return AltDSS_COM_CheckError();
    }    
    return AltDSS_COM_SetStrs(dss_capi.Reclosers_Set_NormalStates, Value);
}

STDMETHODIMP CReclosers::get_State(VARIANT* Value)
{
    if (Value == nullptr)
    {
        return E_POINTER;
    }
    if (dss_capi.DSS_Get_APILevel(dss_capi_ctx) < 20260130)
    {
        ::VariantClear(Value);
        Value->vt = VT_I4;
        Value->lVal = dss_capi.Reclosers_Get_State(dss_capi_ctx);
        return AltDSS_COM_CheckError();        
    }
    return AltDSS_COM_GetStrs(dss_capi.Reclosers_Get_States, Value);
}

STDMETHODIMP CReclosers::put_State(VARIANT Value)
{
    int32_t intValue;
    if (AltDSS_COM_VarInt_CtrlAction(&Value, &intValue))
    {
        dss_capi.Reclosers_Set_State(dss_capi_ctx, intValue);
        return AltDSS_COM_CheckError();
    }    
    return AltDSS_COM_SetStrs(dss_capi.Reclosers_Set_States, Value);
}

STDMETHODIMP CReclosers::get_PhSlowPickup(double* Value)
{
    if (Value == nullptr)
    {
        return E_POINTER;
    }
    *Value = dss_capi.Reclosers_Get_PhSlowPickup(dss_capi_ctx);
    return AltDSS_COM_CheckError();
}

STDMETHODIMP CReclosers::put_PhSlowPickup(double Value)
{
    dss_capi.Reclosers_Set_PhSlowPickup(dss_capi_ctx, Value);
    return AltDSS_COM_CheckError();
}

STDMETHODIMP CReclosers::get_GndSlowPickup(double* Value)
{
    if (Value == nullptr)
    {
        return E_POINTER;
    }
    *Value = dss_capi.Reclosers_Get_GndSlowPickup(dss_capi_ctx);
    return AltDSS_COM_CheckError();
}

STDMETHODIMP CReclosers::put_GndSlowPickup(double Value)
{
    dss_capi.Reclosers_Set_GndSlowPickup(dss_capi_ctx, Value);
    return AltDSS_COM_CheckError();
}

STDMETHODIMP CReclosers::get_RatedCurrent(double* Value)
{
    if (Value == nullptr)
    {
        return E_POINTER;
    }
    *Value = dss_capi.Reclosers_Get_RatedCurrent(dss_capi_ctx);
    return AltDSS_COM_CheckError();
}

STDMETHODIMP CReclosers::put_RatedCurrent(double Value)
{
    dss_capi.Reclosers_Set_RatedCurrent(dss_capi_ctx, Value);
    return AltDSS_COM_CheckError();
}

STDMETHODIMP CReclosers::get_InterruptingRating(double* Value)
{
    if (Value == nullptr)
    {
        return E_POINTER;
    }
    *Value = dss_capi.Reclosers_Get_InterruptingRating(dss_capi_ctx);
    return AltDSS_COM_CheckError();
}

STDMETHODIMP CReclosers::put_InterruptingRating(double Value)
{
    dss_capi.Reclosers_Set_InterruptingRating(dss_capi_ctx, Value);
    return AltDSS_COM_CheckError();
}

STDMETHODIMP CReclosers::get_PhaseTrip(double* Value)
{
    if (Value == nullptr)
    {
        return E_POINTER;
    }
    *Value = dss_capi.Reclosers_Get_PhaseTrip(dss_capi_ctx);
    return AltDSS_COM_CheckError();
}

STDMETHODIMP CReclosers::put_PhaseTrip(double Value)
{
    dss_capi.Reclosers_Set_PhaseTrip(dss_capi_ctx, Value);
    return AltDSS_COM_CheckError();
}

STDMETHODIMP CReclosers::get_PhaseInst(double* Value)
{
    if (Value == nullptr)
    {
        return E_POINTER;
    }
    *Value = dss_capi.Reclosers_Get_PhaseInst(dss_capi_ctx);
    return AltDSS_COM_CheckError();
}

STDMETHODIMP CReclosers::put_PhaseInst(double Value)
{
    dss_capi.Reclosers_Set_PhaseInst(dss_capi_ctx, Value);
    return AltDSS_COM_CheckError();
}

STDMETHODIMP CReclosers::get_GroundTrip(double* Value)
{
    if (Value == nullptr)
    {
        return E_POINTER;
    }
    *Value = dss_capi.Reclosers_Get_GroundTrip(dss_capi_ctx);
    return AltDSS_COM_CheckError();
}

STDMETHODIMP CReclosers::put_GroundTrip(double Value)
{
    dss_capi.Reclosers_Set_GroundTrip(dss_capi_ctx, Value);
    return AltDSS_COM_CheckError();
}

STDMETHODIMP CReclosers::get_GroundInst(double* Value)
{
    if (Value == nullptr)
    {
        return E_POINTER;
    }
    *Value = dss_capi.Reclosers_Get_GroundInst(dss_capi_ctx);
    return AltDSS_COM_CheckError();
}

STDMETHODIMP CReclosers::put_GroundInst(double Value)
{
    dss_capi.Reclosers_Set_GroundInst(dss_capi_ctx, Value);
    return AltDSS_COM_CheckError();
}

