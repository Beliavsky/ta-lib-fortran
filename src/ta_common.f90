!> TA-Lib's common definitions and global settings (src/ta_common/ta_global.c and
!> src/ta_func/ta_utility.c, Copyright (c) 1999-2027 Mario Fortier, BSD-3-Clause):
!> the unstable periods, the candle settings and the EMA variation, with their
!> setters, and the helpers of the translated functions.
module ta_common
use, intrinsic :: iso_fortran_env, only: int64
use, intrinsic :: ieee_arithmetic, only: ieee_fma, ieee_is_finite, ieee_is_nan
use ta_defs
implicit none
private
public :: dp, sp, int64, ieee_fma, ieee_is_finite, ieee_is_nan, ta_candle_setting, &
   ta_globals_t, TA_Globals, c_ceil, c_floor, c_isinf, c_fmin, c_fmax, TA_Initialize, &
   TA_Shutdown, TA_SetUnstablePeriod, TA_GetUnstablePeriod, TA_SetEMAVariation, &
   TA_GetEMAVariation, TA_SetCandleSettings, TA_RestoreCandleDefaultSettings, &
   TA_SetCompatibility, TA_GetCompatibility
public :: TA_SUCCESS, TA_BAD_PARAM, TA_ALLOC_ERR, TA_OUT_OF_RANGE_START_INDEX, &
   TA_OUT_OF_RANGE_END_INDEX, TA_INTERNAL_ERROR, TA_INTEGER_DEFAULT, TA_REAL_DEFAULT, &
   TA_INDEX_MAX, TA_FUNC_UNST_COUNT, TA_FUNC_UNST_ALL, TA_NB_CANDLE_SETTING, &
   TA_UNSTABLE_AUTO_PREC_4, TA_UNSTABLE_AUTO_PREC_8

integer, parameter :: dp = kind(1.0d0), sp = kind(1.0)

!> a candle setting: what a candle's part is compared with (TA_CandleSetting)
type :: ta_candle_setting
   integer :: settingType = 0
   integer :: rangeType = 0
   integer :: avgPeriod = 0
   real(kind=dp) :: factor = 0
end type ta_candle_setting

!> TA-Lib's global settings (TA_LibcPriv)
type :: ta_globals_t
   integer :: unstablePeriod(0:TA_FUNC_UNST_COUNT - 1) = 0
   type(ta_candle_setting) :: candleSettings(0:TA_NB_CANDLE_SETTING - 1)
   integer :: emaVariation = 0
end type ta_globals_t

type(ta_candle_setting), parameter :: candle_defaults(0:TA_NB_CANDLE_SETTING - 1) = [ &
   ta_candle_setting(TA_BodyLong, TA_RangeType_RealBody, 10, 1.0_dp), &
   ta_candle_setting(TA_BodyVeryLong, TA_RangeType_RealBody, 10, 3.0_dp), &
   ta_candle_setting(TA_BodyShort, TA_RangeType_RealBody, 10, 1.0_dp), &
   ta_candle_setting(TA_BodyDoji, TA_RangeType_HighLow, 10, 0.1_dp), &
   ta_candle_setting(TA_ShadowLong, TA_RangeType_RealBody, 0, 1.0_dp), &
   ta_candle_setting(TA_ShadowVeryLong, TA_RangeType_RealBody, 0, 2.0_dp), &
   ta_candle_setting(TA_ShadowShort, TA_RangeType_Shadows, 10, 1.0_dp), &
   ta_candle_setting(TA_ShadowVeryShort, TA_RangeType_HighLow, 10, 0.1_dp), &
   ta_candle_setting(TA_Near, TA_RangeType_HighLow, 5, 0.2_dp), &
   ta_candle_setting(TA_Far, TA_RangeType_HighLow, 5, 0.6_dp), &
   ta_candle_setting(TA_Equal, TA_RangeType_HighLow, 5, 0.05_dp)]

!> the global settings, with the candle defaults loaded
type(ta_globals_t), save :: TA_Globals = ta_globals_t(0, candle_defaults, 0)

contains

! ---------------------------------------------------------------- helpers

!> C's ceil and floor, as doubles
elemental real(kind=dp) function c_ceil(x)
real(kind=dp), intent(in) :: x
c_ceil = x
if (.not. ieee_is_finite(x)) return
c_ceil = aint(x)
if (c_ceil < x) c_ceil = c_ceil + 1
end function c_ceil

elemental real(kind=dp) function c_floor(x)
real(kind=dp), intent(in) :: x
c_floor = x
if (.not. ieee_is_finite(x)) return
c_floor = aint(x)
if (c_floor > x) c_floor = c_floor - 1
end function c_floor

elemental logical function c_isinf(x)
real(kind=dp), intent(in) :: x
c_isinf = .not. ieee_is_finite(x) .and. .not. ieee_is_nan(x)
end function c_isinf

!> C's fmin and fmax: a NaN operand gives the other
elemental real(kind=dp) function c_fmin(a, b)
real(kind=dp), intent(in) :: a, b
if (ieee_is_nan(a)) then
   c_fmin = b
else if (ieee_is_nan(b)) then
   c_fmin = a
else
   c_fmin = min(a, b)
end if
end function c_fmin

elemental real(kind=dp) function c_fmax(a, b)
real(kind=dp), intent(in) :: a, b
if (ieee_is_nan(a)) then
   c_fmax = b
else if (ieee_is_nan(b)) then
   c_fmax = a
else
   c_fmax = max(a, b)
end if
end function c_fmax

! ---------------------------------------------------------------- settings

!> reset the global settings to their defaults (TA-Lib needs no other initialization)
integer function TA_Initialize() result(r)
TA_Globals = ta_globals_t(0, candle_defaults, 0)
r = TA_SUCCESS
end function TA_Initialize

integer function TA_Shutdown() result(r)
TA_Globals = ta_globals_t(0, candle_defaults, 0)
r = TA_SUCCESS
end function TA_Shutdown

!> set the unstable period of a function (an id TA_FUNC_UNST_*, or TA_FUNC_UNST_ALL):
!> a number of bars, or TA_UNSTABLE_AUTO_PREC_4 or TA_UNSTABLE_AUTO_PREC_8
integer function TA_SetUnstablePeriod(id, unstablePeriod) result(r)
integer, intent(in) :: id, unstablePeriod
r = TA_BAD_PARAM
if (id /= TA_FUNC_UNST_ALL .and. (id < 0 .or. id >= TA_FUNC_UNST_COUNT)) return
if ((unstablePeriod < 0 .or. unstablePeriod > TA_INDEX_MAX) .and. &
   unstablePeriod /= TA_UNSTABLE_AUTO_PREC_4 .and. unstablePeriod /= TA_UNSTABLE_AUTO_PREC_8) return
if (id == TA_FUNC_UNST_ALL) then
   TA_Globals%unstablePeriod = unstablePeriod
else
   TA_Globals%unstablePeriod(id) = unstablePeriod
end if
r = TA_SUCCESS
end function TA_SetUnstablePeriod

integer function TA_GetUnstablePeriod(id) result(p)
integer, intent(in) :: id
p = 0
if (id >= 0 .and. id < TA_FUNC_UNST_COUNT) p = TA_Globals%unstablePeriod(id)
end function TA_GetUnstablePeriod

!> TA_EMAVariation_SMA_SEED (the default) or TA_EMAVariation_FIRST_BAR_SEED
integer function TA_SetEMAVariation(value) result(r)
integer, intent(in) :: value
r = TA_BAD_PARAM
if (value < 0 .or. value > TA_EMAVariation_FIRST_BAR_SEED) return
TA_Globals%emaVariation = value
r = TA_SUCCESS
end function TA_SetEMAVariation

integer function TA_GetEMAVariation() result(v)
v = TA_Globals%emaVariation
end function TA_GetEMAVariation

!> set what a candle setting compares with: the range type, the number of previous
!> candles averaged and the factor
integer function TA_SetCandleSettings(settingType, rangeType, avgPeriod, factor) result(r)
integer, intent(in) :: settingType, rangeType, avgPeriod
real(kind=dp), intent(in) :: factor
r = TA_BAD_PARAM
if (settingType < 0 .or. settingType >= TA_NB_CANDLE_SETTING) return
if (rangeType < 0 .or. rangeType > TA_RangeType_Shadows) return
if (avgPeriod < 0 .or. avgPeriod > TA_INDEX_MAX) return
if (.not. (factor >= 0 .and. factor <= huge(1.0_dp))) return
TA_Globals%candleSettings(settingType) = ta_candle_setting(settingType, rangeType, avgPeriod, factor)
r = TA_SUCCESS
end function TA_SetCandleSettings

!> restore the default of a candle setting (or of all: TA_AllCandleSettings)
integer function TA_RestoreCandleDefaultSettings(settingType) result(r)
integer, intent(in) :: settingType
r = TA_SUCCESS
if (settingType == TA_AllCandleSettings) then
   TA_Globals%candleSettings = candle_defaults
else if (settingType < 0 .or. settingType >= TA_NB_CANDLE_SETTING) then
   r = TA_BAD_PARAM
else
   TA_Globals%candleSettings(settingType) = candle_defaults(settingType)
end if
end function TA_RestoreCandleDefaultSettings

!> deprecated and inert in TA-Lib since 0.8.1
integer function TA_SetCompatibility(value) result(r)
integer, intent(in) :: value
r = TA_SUCCESS
if (.false.) r = value
end function TA_SetCompatibility

integer function TA_GetCompatibility() result(v)
v = TA_COMPATIBILITY_DEFAULT
end function TA_GetCompatibility

end module ta_common
