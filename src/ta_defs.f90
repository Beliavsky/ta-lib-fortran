!> TA-Lib's enumerations and constants (include/ta_defs.h, Copyright (c) 1999-2027
!> Mario Fortier, BSD-3-Clause), written by tools/make_defs.py.
module ta_defs
implicit none
public

! TA_RetCode
integer, parameter :: TA_SUCCESS = 0
integer, parameter :: TA_LIB_NOT_INITIALIZE = 1
integer, parameter :: TA_BAD_PARAM = 2
integer, parameter :: TA_ALLOC_ERR = 3
integer, parameter :: TA_GROUP_NOT_FOUND = 4
integer, parameter :: TA_FUNC_NOT_FOUND = 5
integer, parameter :: TA_INVALID_HANDLE = 6
integer, parameter :: TA_INVALID_PARAM_HOLDER = 7
integer, parameter :: TA_INVALID_PARAM_HOLDER_TYPE = 8
integer, parameter :: TA_INVALID_PARAM_FUNCTION = 9
integer, parameter :: TA_INPUT_NOT_ALL_INITIALIZE = 10
integer, parameter :: TA_OUTPUT_NOT_ALL_INITIALIZE = 11
integer, parameter :: TA_OUT_OF_RANGE_START_INDEX = 12
integer, parameter :: TA_OUT_OF_RANGE_END_INDEX = 13
integer, parameter :: TA_INVALID_LIST_TYPE = 14
integer, parameter :: TA_BAD_OBJECT = 15
integer, parameter :: TA_NOT_SUPPORTED = 16
integer, parameter :: TA_INSUFFICIENT_HISTORY = 17
integer, parameter :: TA_INTERNAL_ERROR = 5000
integer, parameter :: TA_UNKNOWN_ERR = 65535

! TA_Compatibility
integer, parameter :: TA_COMPATIBILITY_DEFAULT = 0
integer, parameter :: TA_COMPATIBILITY_METASTOCK = 1

! TA_MAType
integer, parameter :: TA_MAType_SMA = 0
integer, parameter :: TA_MAType_EMA = 1
integer, parameter :: TA_MAType_WMA = 2
integer, parameter :: TA_MAType_DEMA = 3
integer, parameter :: TA_MAType_TEMA = 4
integer, parameter :: TA_MAType_TRIMA = 5
integer, parameter :: TA_MAType_KAMA = 6
integer, parameter :: TA_MAType_MAMA = 7
integer, parameter :: TA_MAType_T3 = 8
integer, parameter :: TA_MAType_HMA = 9
integer, parameter :: TA_MAType_DISABLED = 10
integer, parameter :: TA_MAType_DEFAULT = 11
integer, parameter :: TA_MAType_ZLEMA = 12
integer, parameter :: TA_MAType_RMA = 13
integer, parameter :: TA_MAType_VIDYA = 14
integer, parameter :: TA_MAType_ALMA = 15
integer, parameter :: TA_MAType_SSF = 16

! TA_FuncUnstId
integer, parameter :: TA_FUNC_UNST_ADX = 0
integer, parameter :: TA_FUNC_UNST_UNUSED_1 = 1
integer, parameter :: TA_FUNC_UNST_ATR = 2
integer, parameter :: TA_FUNC_UNST_CMO = 3
integer, parameter :: TA_FUNC_UNST_DX = 4
integer, parameter :: TA_FUNC_UNST_EMA = 5
integer, parameter :: TA_FUNC_UNST_HT_DCPERIOD = 6
integer, parameter :: TA_FUNC_UNST_HT_DCPHASE = 7
integer, parameter :: TA_FUNC_UNST_HT_PHASOR = 8
integer, parameter :: TA_FUNC_UNST_HT_SINE = 9
integer, parameter :: TA_FUNC_UNST_HT_TRENDLINE = 10
integer, parameter :: TA_FUNC_UNST_HT_TRENDMODE = 11
integer, parameter :: TA_FUNC_UNST_UNUSED_12 = 12
integer, parameter :: TA_FUNC_UNST_KAMA = 13
integer, parameter :: TA_FUNC_UNST_MAMA = 14
integer, parameter :: TA_FUNC_UNST_UNUSED_15 = 15
integer, parameter :: TA_FUNC_UNST_MINUS_DI = 16
integer, parameter :: TA_FUNC_UNST_MINUS_DM = 17
integer, parameter :: TA_FUNC_UNST_NATR = 18
integer, parameter :: TA_FUNC_UNST_PLUS_DI = 19
integer, parameter :: TA_FUNC_UNST_PLUS_DM = 20
integer, parameter :: TA_FUNC_UNST_RSI = 21
integer, parameter :: TA_FUNC_UNST_UNUSED_22 = 22
integer, parameter :: TA_FUNC_UNST_T3 = 23
integer, parameter :: TA_FUNC_UNST_RMA = 24
integer, parameter :: TA_FUNC_UNST_HA = 25
integer, parameter :: TA_FUNC_UNST_RVI = 26
integer, parameter :: TA_FUNC_UNST_FRAMA = 27
integer, parameter :: TA_FUNC_UNST_MCGD = 28
integer, parameter :: TA_FUNC_UNST_VIDYA = 29
integer, parameter :: TA_FUNC_UNST_STC = 30
integer, parameter :: TA_FUNC_UNST_SWAK_GAUSS = 31
integer, parameter :: TA_FUNC_UNST_SWAK_BUTTER = 32
integer, parameter :: TA_FUNC_UNST_SWAK_HP = 33
integer, parameter :: TA_FUNC_UNST_SWAK_2PHP = 34
integer, parameter :: TA_FUNC_UNST_SWAK_BP = 35
integer, parameter :: TA_FUNC_UNST_FISHER = 36
integer, parameter :: TA_FUNC_UNST_SSF = 37
integer, parameter :: TA_FUNC_UNST_ALL = 65535

! TA_EMAVariation
integer, parameter :: TA_EMAVariation_SMA_SEED = 0
integer, parameter :: TA_EMAVariation_FIRST_BAR_SEED = 1

! TA_RangeType
integer, parameter :: TA_RangeType_RealBody = 0
integer, parameter :: TA_RangeType_HighLow = 1
integer, parameter :: TA_RangeType_Shadows = 2

! TA_CandleSettingType
integer, parameter :: TA_BodyLong = 0
integer, parameter :: TA_BodyVeryLong = 1
integer, parameter :: TA_BodyShort = 2
integer, parameter :: TA_BodyDoji = 3
integer, parameter :: TA_ShadowLong = 4
integer, parameter :: TA_ShadowVeryLong = 5
integer, parameter :: TA_ShadowShort = 6
integer, parameter :: TA_ShadowVeryShort = 7
integer, parameter :: TA_Near = 8
integer, parameter :: TA_Far = 9
integer, parameter :: TA_Equal = 10
integer, parameter :: TA_AllCandleSettings = 11

! other constants
integer, parameter :: TA_FUNC_UNST_COUNT = 38
integer, parameter :: TA_INDEX_MAX = 100000000
integer, parameter :: TA_UNSTABLE_AUTO_PREC_4 = 100000004
integer, parameter :: TA_UNSTABLE_AUTO_PREC_8 = 100000008
integer, parameter :: TA_INTEGER_DEFAULT = -2147483647 - 1
integer, parameter :: TA_NB_CANDLE_SETTING = 11

!> the default of a real optional input
real(kind(1.0d0)), parameter :: TA_REAL_DEFAULT = -4.0d37
end module ta_defs
