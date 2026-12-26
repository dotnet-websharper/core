// $begin{copyright}
//
// This file is part of WebSharper
//
// Copyright (c) 2008-2026 IntelliFactory
//
// Licensed under the Apache License, Version 2.0 (the "License"); you
// may not use this file except in compliance with the License.  You may
// obtain a copy of the License at
//
//     http://www.apache.org/licenses/LICENSE-2.0
//
// Unless required by applicable law or agreed to in writing, software
// distributed under the License is distributed on an "AS IS" BASIS,
// WITHOUT WARRANTIES OR CONDITIONS OF ANY KIND, either express or
// implied.  See the License for the specific language governing
// permissions and limitations under the License.
//
// $end{copyright}

namespace WebSharper

open WebSharper.JavaScript
open System.Runtime.InteropServices
open System

type private D = System.DateTime
type private K = System.DateTimeKind
type internal TS = System.TimeSpan
type private DO = System.DateTimeOffset

[<JavaScript>]
[<Name "DateUtil">]
module private DateTimeHelpers =
    let DatePortion (d: float) =
        let e = Date(d)
        Date(       
            e.GetFullYear(),
            e.GetMonth(),
            e.GetDate()
        ).GetTime()
        |> As<D>        

    let TimePortion (d: float) =
        let e = Date(d)
        TS(
            0,
            e.GetHours(), 
            e.GetMinutes(), 
            e.GetSeconds(), 
            e.GetMilliseconds()
        )        
        |> As<TS>        

    let AddYears(d: float, years) =
        let e = Date(d)
        // Feb 29 + 1 year = Feb 28, like .NET
        let daysInTarget = Date(e.GetFullYear() + years, e.GetMonth() + 1, 0).GetDate()
        Date(   
            e.GetFullYear() + years,
            e.GetMonth(),
            min (e.GetDate()) daysInTarget,
            e.GetHours(),
            e.GetMinutes(),
            e.GetSeconds(),
            e.GetMilliseconds()
        ).GetTime()
        |> As<D>        

    let AddMonths(d: float, months: int) =
        let e = Date(d)
        // like .NET, the day is clamped to the length of the target month (Jan 31 + 1 month = Feb 28/29)
        let daysInTarget = Date(e.GetFullYear(), e.GetMonth() + months + 1, 0).GetDate()
        Date(   
            e.GetFullYear(),
            e.GetMonth() + months,
            min (e.GetDate()) daysInTarget,
            e.GetHours(),
            e.GetMinutes(),
            e.GetSeconds(),
            e.GetMilliseconds()
        ).GetTime()    
        |> As<D>        

    let TryParse (s: string) =
        let d = Date.Parse(s)   
        if JS.IsNaN(d) then
            None
        else Some d

    /// DateTime.TryParse, the out value is DateTime.MinValue when parsing fails
    let TryParseTo (s: string, res: byref<D>) =
        match TryParse s with
        | Some d ->
            res <- As<D> d
            true
        | _ ->
            res <- D.MinValue
            false

    let Parse (s: string) =
        match TryParse s with
        | Some d -> d
        | _ ->
            failwith "Failed to parse date string."

    [<Direct "(new Date($d)).toLocaleDateString(undefined, {year: 'numeric', month: 'long', day: 'numeric', weekday: 'long'})">]
    let LongDate (d: obj) = X<string>
     
    [<Direct "(new Date($d)).toLocaleTimeString(undefined, {hour: '2-digit', minute: '2-digit', hour12: false})">]
    let ShortTime (d: obj) = X<string>

    [<Direct "(new Date($d)).toLocaleTimeString(undefined, {hour: '2-digit', minute: '2-digit', second: '2-digit', hour12: false})">]
    let LongTime (d: obj) = X<string>

    [<Direct "var d = new Date($y, $mo - 1, $d, $h, $m, $s, $ms); if ($y < 100) d.setFullYear($y); return d.getTime()">]
    let CreateUnchecked(y: int, mo: int, d: int, h: int, m: int, s: int, ms: int) = X<DateTime>

    /// The constructor throws for components outside the calendar (2023-02-29, month 13, hour 24), as in .NET,
    /// instead of rolling over into the next month or day.
    let Validate(y: int, mo: int, d: int, h: int, m: int, s: int, ms: int) =
        let leap = y % 4 = 0 && (y % 100 <> 0 || y % 400 = 0)
        let days =
            match mo with
            | 2 -> if leap then 29 else 28
            | 4 | 6 | 9 | 11 -> 30
            | _ -> 31
        if y < 1 || y > 9999 || mo < 1 || mo > 12 || d < 1 || d > days then
            raise (System.ArgumentOutOfRangeException(null, "Year, Month, and Day parameters describe an un-representable DateTime."))
        if h < 0 || h > 23 || m < 0 || m > 59 || s < 0 || s > 59 then
            raise (System.ArgumentOutOfRangeException(null, "Hour, Minute, and Second parameters describe an un-representable DateTime."))
        if ms < 0 || ms > 999 then
            raise (System.ArgumentOutOfRangeException("millisecond", "Valid values are between 0 and 999, inclusive."))

    let Create(y: int, mo: int, d: int, h: int, m: int, s: int, ms: int) =
        Validate(y, mo, d, h, m, s, ms)
        CreateUnchecked(y, mo, d, h, m, s, ms)

    [<Direct "var d = new Date(Date.UTC($y, $mo - 1, $d, $h, $m, $s)); if ($y < 100) d.setUTCFullYear($y); return d.getTime()">]
    let CreateUtcUnchecked(y: int, mo: int, d: int, h: int, m: int, s: int) = X<DateTime>

    /// DateTimeKind.Utc: the components are UTC; otherwise local, like the constructor without a kind
    let CreateWithKind(y: int, mo: int, d: int, h: int, m: int, s: int, kind: System.DateTimeKind) =
        if kind = System.DateTimeKind.Utc then
            Validate(y, mo, d, h, m, s, 0)
            CreateUtcUnchecked(y, mo, d, h, m, s)
        else Create(y, mo, d, h, m, s, 0)

    [<Direct "var d = new Date($t); return Math.round((Date.UTC(d.getFullYear(), d.getMonth(), d.getDate()) - Date.UTC(d.getFullYear(), 0, 1)) / 864e5) + 1">]
    let DayOfYear (t: DateTime) = X<int>

    /// by calendar day, so a DST change doesn't move the time of day
    [<Direct "var d = new Date($t); return new Date(d.getFullYear(), d.getMonth(), d.getDate() + $days).getTime()">]
    let AddCalendarDays (t: DateTime, days: int) = X<DateTime>

    /// .NET ticks count 100 ns intervals of the wall-clock time from 0001-01-01; the value here is a UTC epoch of
    /// the local time, so shift by the local offset first.
    [<Direct "var t = $d - new Date($d).getTimezoneOffset() * 60000 + 62135596800000; return BigInt(Math.trunc(t)) * 10000n + BigInt(Math.round((t - Math.trunc(t)) * 1E4))">]
    let Ticks (d: DateTime) = X<int64>
                
// DateTime is represented as an UTC epoch for remoting purposes.
// Properties for getting sub-dates/times like Day or Hour convert it to local time on the client for easier display purposes.
// This is inconsistent, but covers most common uses.
// If you need UTC time details, use .JS and its UTC methods.
[<Proxy(typeof<System.DateTime>)>]
[<Type "number">]
type private DateTimeProxy =
    [<Inline "0">]
    new () = {}

    [<Inline; Pure>]
    static member CtorProxy (y: int, mo: int, d: int) = 
        DateTimeHelpers.Create(y, mo, d, 0, 0, 0, 0)

    [<Inline; Pure>]
    static member CtorProxy (y: int, mo: int, d: int, h: int, m: int, s: int) = 
        DateTimeHelpers.Create(y, mo, d, h, m, s, 0)

    [<Inline; Pure>]
    static member CtorProxy (y: int, mo: int, d: int, h: int, m: int, s: int, ms: int) = 
        DateTimeHelpers.Create(y, mo, d, h, m, s, ms)

    [<Inline; Pure>]
    static member CtorProxy (y: int, mo: int, d: int, h: int, m: int, s: int, kind: System.DateTimeKind) = 
        DateTimeHelpers.CreateWithKind(y, mo, d, h, m, s, kind)
    
    static member Now
        with [<Inline "Date.now()">] get() = X<D>

    static member UtcNow
        with [<Inline "Date.now()">] get() = X<D>
    
    [<Inline "1">]
    member this.Kind = X<System.DateTimeKind>

    [<Inline>]
    member this.ToString(format: string) = DateTime.DateFormatter (As this) format

    member this.Date 
        with [<Inline; JavaScript>] get() : D = DateTimeHelpers.DatePortion(As this)

    static member Today
        with [<Inline; JavaScript>] get() = DateTimeProxy.Now.Date  

    member this.TimeOfDay 
        with [<Inline; JavaScript>] get() = DateTimeHelpers.TimePortion(As this)

    member this.Year
        with [<Inline; JavaScript>] get() = Date(As<float> this).GetFullYear()

    member this.Month 
        with [<Inline; JavaScript>] get() = Date(As<float> this).GetMonth() + 1

    member this.Day 
        with [<Inline; JavaScript>] get() = Date(As<float> this).GetDate()

    member this.Hour 
        with [<Inline; JavaScript>] get() = Date(As<float> this).GetHours()
                                                  
    member this.Minute 
        with [<Inline; JavaScript>] get() = Date(As<float> this).GetMinutes()
    
    member this.Second 
        with [<Inline; JavaScript>] get() = Date(As<float> this).GetSeconds()

    member this.Millisecond 
        with [<Inline; JavaScript>] get() = Date(As<float> this).GetMilliseconds()
    
    member this.DayOfWeek 
        with [<Inline; JavaScript>] get() = As<System.DayOfWeek>(Date(As<float> this).GetDay())

    member this.DayOfYear
        with [<Inline; JavaScript>] get() = DateTimeHelpers.DayOfYear(As<DateTime> this)

    member this.Ticks
        with [<Inline; JavaScript>] get() = DateTimeHelpers.Ticks(As<DateTime> this)

    [<Inline "$this + $t">]
    member this.Add(t: TS) = X<D>
                            
    [<Inline "$this - $t">]
    member this.Subtract(t: TS) = X<D>

    [<Inline "$this - $d">]
    member this.Subtract(d: D) = X<TS>

    [<Inline; JavaScript>]
    member this.AddYears(years: int) : D = DateTimeHelpers.AddYears(As this, years)

    [<Inline; JavaScript>]
    member this.AddMonths(months: int) : D = DateTimeHelpers.AddMonths(As this, months)

    [<Inline; JavaScript>]
    member this.AddDays(days: float) : D =
        this.Add(TS.FromDays days)

    [<Inline; JavaScript>]
    member this.AddHours(hours: float) : D =
        this.Add(TS.FromHours hours)

    [<Inline; JavaScript>]
    member this.AddMinutes(minutes: float) : D =
        this.Add (TS.FromMinutes minutes)

    [<Inline; JavaScript>]
    member this.AddSeconds(seconds: float) : D =
        this.Add (TS.FromSeconds seconds)

    [<Inline; JavaScript>]
    member this.AddMilliseconds(msec: float) : D =
        this.Add (TS.FromMilliseconds msec)

    [<Inline; JavaScript>]
    member this.AddTicks(ticks: int64) : D =
        this.Add (TS.FromTicks ticks)

    [<Inline "new Date($this).toLocaleDateString()">]
    member this.ToShortDateString() = X<string>
    
    [<Inline; JavaScript>]
    member this.ToLongDateString() = DateTimeHelpers.LongDate(this)
    
    [<Inline; JavaScript>]
    member this.ToShortTimeString() = DateTimeHelpers.ShortTime(this)

    [<Inline; JavaScript>]
    member this.ToLongTimeString() = DateTimeHelpers.LongTime(this)

    [<Inline; JavaScript>]
    static member Parse(s) = As<D>(DateTimeHelpers.Parse(s))

    [<Inline; JavaScript>]
    static member TryParse(s, [<Out>] res: byref<D>) =
        DateTimeHelpers.TryParseTo(s, &res)

    /// 9999-12-31 23:59:59.999 local time (the server sends DateTime.MaxValue as that local time too)
    static member MaxValue
        with [<Inline; JavaScript>] get () = DateTimeHelpers.CreateUnchecked(9999, 12, 31, 23, 59, 59, 999)

    /// 0001-01-01 00:00 local time, as the server sends DateTime.MinValue
    static member MinValue
        with [<Inline; JavaScript>] get () = DateTimeHelpers.CreateUnchecked(1, 1, 1, 0, 0, 0, 0)

    [<Inline "$a + $b">]
    static member (+) (a: D, b: TS) = X<D>

    [<Inline "$a - $b">]
    static member (-) (a: D, b: TS) = X<D>

    [<Inline "$a - $b">]
    static member (-) (a: D, b: D) = X<TS>

    [<Inline "$a == $b">]
    static member op_Equality (a: D, b: D) = X<bool>

    [<Inline "$a != $b">]
    static member op_Inequality (a: D, b: D) = X<bool>

    [<Inline "$a > $b">]
    static member op_GreaterThan (a: D, b: D) = X<bool>

    [<Inline "$a < $b">]
    static member op_LessThan (a: D, b: D) = X<bool>

    [<Inline "$a >= $b">]
    static member op_GreaterThanOrEqual (a: D, b: D) = X<bool>

    [<Inline "$a <= $b">]
    static member op_LessThanOrEqual (a: D, b: D) = X<bool>

    [<Inline "new Date($y, $mo, 0).getDate()">]
    static member DaysInMonth (y: int, mo: int) = X<int>

    [<Inline "new Date($y, 1, 29).getDate() == 29">]
    static member IsLeapYear (y: int) = X<bool>

[<Proxy(typeof<System.DateTimeOffset>)>]
[<Prototype false>]
[<Name "DateTimeOffset">]
[<Type "{d: number, o: number}">]
// "d" contains UTC epoch time
// "o" contains time zone offset in minutes
type private DateTimeOffsetProxy [<Inline "{d: $d, o: $o}">] (d: D, o: int) =

    [<Inline>]
    new (d: D, o: TS) = DateTimeOffsetProxy(d, int o.TotalMinutes) 

    [<Inline>]
    new (d: D) = DateTimeOffsetProxy(d, 0) 

    [<Inline "$this.d">]
    member this.DateTime = X<D>

    [<Inline "$this.o * 60000">]
    member this.Offset = X<TS>

    [<Direct "var d = new Date(); return { d: d.getTime(), o: -d.getTimezoneOffset() } ">]
    static member Now = X<DO>

    [<Inline "{ d: Date.now(), o: 0 }">]
    static member UtcNow = X<DO>
        
    [<Inline>]
    member this.ToLocalTime() =
        DO(d, As<TS>(Date().GetTimezoneOffset()))
        
    [<Inline>]
    member this.ToUniversalTime() =
        DO(d, TS.Zero)

    [<Inline>]
    member this.UtcDateTime = d

    [<Inline>]
    member this.TimeOfDay = d.TimeOfDay

    [<Inline>]
    member this.Year = d.Year

    [<Inline>]
    member this.Month = d.Month

    [<Inline>]
    member this.Day = d.Day

    [<Inline>]
    member this.Hour = d.Hour
                                                  
    [<Inline>]
    member this.Minute = d.Minute
    
    [<Inline>]
    member this.Second = d.Second

    [<Inline>]
    member this.Millisecond = d.Millisecond
    
    [<Inline>]
    member this.DayOfWeek = d.DayOfWeek

    [<Inline>]
    member this.Ticks = d.Ticks

    [<Inline>]
    member this.Add(t: TS) = DateTimeOffsetProxy(d.Add(t), o)
                            
    [<Inline>]
    member this.Subtract(t: TS) = DateTimeOffsetProxy(d.Subtract(t), o)

    [<Inline>]
    member this.Subtract(o: DO) = d.Subtract(o?d: D)

    [<Inline>]
    member this.AddYears(years: int) = DateTimeOffsetProxy(d.AddYears(years), o)

    [<Inline>]
    member this.AddMonths(months: int) = DateTimeOffsetProxy(d.AddMonths(months), o)

    [<Inline>]
    member this.AddDays(days: float) = DateTimeOffsetProxy(d.AddDays(days), o)

    [<Inline>]
    member this.AddHours(hours: float) = DateTimeOffsetProxy(d.AddHours(hours), o)

    [<Inline>]
    member this.AddMinutes(minutes: float) = DateTimeOffsetProxy(d.AddMinutes(minutes), o)

    [<Inline>]
    member this.AddSeconds(seconds: float) = DateTimeOffsetProxy(d.AddSeconds(seconds), o)

    [<Inline>]
    member this.AddMilliseconds(msec: float) = DateTimeOffsetProxy(d.AddMilliseconds(msec), o)

    [<Inline>]
    member this.AddTicks(ticks: int64) = DateTimeOffsetProxy(d.AddTicks(ticks), o)

    [<Inline>]
    static member (+) (a: DO, b: TS) = a.Add(b)

    [<Inline>]
    static member (-) (a: DO, b: TS) = a.Subtract(b)

    [<Inline>]
    static member (-) (a: DO, b: DO) = a.Subtract(b)

    [<Inline "$a.d == $b.d">]
    static member op_Equality (a: DO, b: DO) = X<bool>

    [<Inline "$a.d != $b.d">]
    static member op_Inequality (a: DO, b: DO) = X<bool>

    [<Inline "$a.d > $b.d">]
    static member op_GreaterThan (a: DO, b: DO) = X<bool>

    [<Inline "$a.d < $b.d">]
    static member op_LessThan (a: DO, b: DO) = X<bool>

    [<Inline "$a.d >= $b.d">]
    static member op_GreaterThanOrEqual (a: DO, b: DO) = X<bool>

    [<Inline "$a.d <= $b.d">]
    static member op_LessThanOrEqual (a: DO, b: DO) = X<bool>

[<JavaScript>]
module private DateOnlyHelpers =
    /// days from 0001-01-01 to 1970-01-01
    [<Literal>]
    let EpochDayNumber = 719162

    [<Inline "Math.round(($t - new Date($t).getTimezoneOffset() * 6E4) / 864E5)">]
    let private daysFromEpoch (t: System.DateOnly) = X<int>

    let DayNumber (t: System.DateOnly) = daysFromEpoch t + EpochDayNumber

    let FromDayNumber (n: int) : System.DateOnly =
        As (DateTimeHelpers.AddCalendarDays(DateTimeHelpers.CreateUnchecked(1970, 1, 1, 0, 0, 0, 0), n - EpochDayNumber))

    [<Inline "new Date($t).setHours(0, 0, 0, $time)">]
    let AddTime (t: System.DateOnly, time: System.TimeOnly) = X<D>

    /// NaN if it is not a date
    let private parse (s: string) : float =
        // without a time, JavaScript reads the ISO format as UTC
        if RegExp("^\\s*\\d{4}-\\d{2}-\\d{2}\\s*$").Test s then
            Date.Parse(s.Trim() + "T00:00:00")
        else
            Date.Parse s

    let TryParse (s: string, res: byref<System.DateOnly>) =
        let d = parse s
        if JS.IsNaN d then
            res <- As D.MinValue
            false
        else
            res <- As (DateTimeHelpers.DatePortion d)
            true

    let Parse (s: string) : System.DateOnly =
        let d = parse s
        if JS.IsNaN d then
            raise (System.FormatException("String '" + s + "' was not recognized as a valid DateOnly."))
        As (DateTimeHelpers.DatePortion d)

/// System.DateOnly: like a DateTime, the milliseconds of local midnight of that day
[<Proxy(typeof<System.DateOnly>)>]
[<Type "number">]
type private DateOnlyProxy =

    [<Inline; Pure>]
    static member CtorProxy (y: int, m: int, d: int) : System.DateOnly = As (DateTimeHelpers.Create(y, m, d, 0, 0, 0, 0))

    [<Inline>]
    static member FromDateTime(dt: D) : System.DateOnly = As (DateTimeHelpers.DatePortion(As dt))

    [<Inline>]
    static member FromDayNumber(dayNumber: int) : System.DateOnly = DateOnlyHelpers.FromDayNumber dayNumber

    static member MinValue with [<Inline; JavaScript>] get() : System.DateOnly = As (DateTimeHelpers.CreateUnchecked(1, 1, 1, 0, 0, 0, 0))
    static member MaxValue with [<Inline; JavaScript>] get() : System.DateOnly = As (DateTimeHelpers.CreateUnchecked(9999, 12, 31, 0, 0, 0, 0))

    member this.DayNumber with [<Inline; JavaScript>] get() = DateOnlyHelpers.DayNumber (As this)

    [<Inline>]
    member this.ToDateTime(time: System.TimeOnly) : D = DateOnlyHelpers.AddTime(As this, time)

    [<Inline>]
    static member Parse(s: string) : System.DateOnly = DateOnlyHelpers.Parse s

    [<Inline>]
    static member TryParse(s: string, [<Out>] res: byref<System.DateOnly>) : bool = DateOnlyHelpers.TryParse(s, &res)

    [<Inline>]
    member this.CompareTo(d: System.DateOnly) = Unchecked.compare (this :> obj) (d :> obj)

    [<Inline "$this == $d">]
    member this.Equals(d: System.DateOnly) = X<bool>

    member this.Year with [<Inline; JavaScript>] get() = (As<D> this).Year
    member this.Month with [<Inline; JavaScript>] get() = (As<D> this).Month
    member this.Day with [<Inline; JavaScript>] get() = (As<D> this).Day
    member this.DayOfWeek with [<Inline; JavaScript>] get() = (As<D> this).DayOfWeek
    member this.DayOfYear with [<Inline; JavaScript>] get() = (As<D> this).DayOfYear
    [<Inline>]
    member this.AddDays(days: int) : System.DateOnly = As (DateTimeHelpers.AddCalendarDays(As this, days))

    [<Inline>]
    member this.AddMonths(months: int) : System.DateOnly = As ((As<D> this).AddMonths months)

    [<Inline>]
    member this.AddYears(years: int) : System.DateOnly = As ((As<D> this).AddYears years)

    [<Inline>]
    override this.ToString() : string = WebSharper.Formatting.FormatDateOnly (As this)

    [<Inline>]
    member this.ToString(format: string) : string =
        (As<D> this).ToString(match format with "o" | "O" -> "yyyy-MM-dd" | f -> f)

    [<Inline>]
    member this.ToShortDateString() : string = WebSharper.Formatting.FormatDateOnly (As this)

    [<Inline>]
    member this.ToLongDateString() : string = (As<D> this).ToString("dddd, dd MMMM yyyy")

    [<Inline "$a == $b">]
    static member op_Equality (a: System.DateOnly, b: System.DateOnly) = X<bool>
    [<Inline "$a != $b">]
    static member op_Inequality (a: System.DateOnly, b: System.DateOnly) = X<bool>
    [<Inline "$a < $b">]
    static member op_LessThan (a: System.DateOnly, b: System.DateOnly) = X<bool>
    [<Inline "$a > $b">]
    static member op_GreaterThan (a: System.DateOnly, b: System.DateOnly) = X<bool>
    [<Inline "$a <= $b">]
    static member op_LessThanOrEqual (a: System.DateOnly, b: System.DateOnly) = X<bool>
    [<Inline "$a >= $b">]
    static member op_GreaterThanOrEqual (a: System.DateOnly, b: System.DateOnly) = X<bool>

[<JavaScript>]
module private TimeOnlyHelpers =
    let Create (h: int, m: int, s: int, ms: int) : System.TimeOnly =
        // checks the ranges like .NET
        DateTimeHelpers.Validate(1, 1, 1, h, m, s, ms)
        As (((h * 60 + m) * 60 + s) * 1000 + ms)

    let OfTimeSpan (t: float, paramName: string) : System.TimeOnly =
        if t < 0. || t >= 864E5 then
            raise (System.ArgumentOutOfRangeException(paramName, "Ticks must be between 0 and TimeOnly.MaxValue.Ticks."))
        As t

    /// Times after midnight start again from zero
    [<Inline "($t % 864E5 + 864E5) % 864E5">]
    let Wrap (t: float) = X<System.TimeOnly>

    let IsBetween (t: System.TimeOnly, start: System.TimeOnly, ``end``: System.TimeOnly) =
        if start <= ``end`` then start <= t && ``end`` > t
        else start <= t || ``end`` > t

    /// NaN if it is not a time
    let private parse (s: string) : float =
        let m = RegExp("^\\s*(\\d{1,2}):(\\d{1,2})(:(\\d{1,2})(\\.\\d+)?)?\\s*([ap]m)?\\s*$", "i").Exec s
        if isNull m then nan else
        let number i = JS.Inline("Number($0[$1] || 0)", m, i) : float
        let h, min, sec = number 1, number 2, number 4
        let fraction : float = JS.Inline("Math.round($0 * 1E7) / 1E4", number 5)
        let pm : int = JS.Inline("$0[6] ? ($0[6].toLowerCase() == 'pm' ? 1 : 0) : -1", m)
        if min > 59. || sec > 59. || h > 23. || pm >= 0 && (h < 1. || h > 12.) then nan else
        let h = if pm >= 0 then h % 12. + float (pm * 12) else h
        ((h * 60. + min) * 60. + sec) * 1000. + fraction

    let TryParse (s: string, res: byref<System.TimeOnly>) =
        let t = parse s
        if JS.IsNaN t then
            res <- As 0
            false
        else
            res <- As t
            true

    let Parse (s: string) : System.TimeOnly =
        let t = parse s
        if JS.IsNaN t then
            raise (System.FormatException("String '" + s + "' was not recognized as a valid TimeOnly."))
        As t

    let Format (t: System.TimeOnly) (format: string) =
        match format with
        | null | "" | "t" -> WebSharper.Formatting.FormatTimeOnly (As t)
        | "o" | "O" -> WebSharper.Formatting.FormatTimeSpanWith (As t) "hh\\:mm\\:ss\\.fffffff"
        | "r" | "R" | "T" -> WebSharper.Formatting.FormatTimeSpanWith (As t) "hh\\:mm\\:ss"
        | _ -> DateTime.DateFormatter (DateTimeHelpers.CreateUnchecked(1, 1, 1, 0, 0, 0, As t)) format

/// System.TimeOnly: the milliseconds since midnight, like a TimeSpan
[<Proxy(typeof<System.TimeOnly>)>]
[<Type "number">]
type private TimeOnlyProxy =

    [<Inline "0">]
    new () = {}

    [<Inline; Pure>]
    static member CtorProxy (h: int, m: int) = TimeOnlyHelpers.Create(h, m, 0, 0)

    [<Inline; Pure>]
    static member CtorProxy (h: int, m: int, s: int) = TimeOnlyHelpers.Create(h, m, s, 0)

    [<Inline; Pure>]
    static member CtorProxy (h: int, m: int, s: int, ms: int) = TimeOnlyHelpers.Create(h, m, s, ms)

    [<Inline; Pure>]
    static member CtorProxy (ticks: int64) = TimeOnlyHelpers.OfTimeSpan(As (TS.FromTicks ticks), "ticks")

    static member MinValue with [<Inline "0">] get() = X<System.TimeOnly>
    static member MaxValue with [<Inline "86399999.9999">] get() = X<System.TimeOnly>

    member this.Hour with [<Inline; JavaScript>] get() = (As<TS> this).Hours
    member this.Minute with [<Inline; JavaScript>] get() = (As<TS> this).Minutes
    member this.Second with [<Inline; JavaScript>] get() = (As<TS> this).Seconds
    member this.Millisecond with [<Inline; JavaScript>] get() = (As<TS> this).Milliseconds
    member this.Ticks with [<Inline; JavaScript>] get() = (As<TS> this).Ticks

    [<Inline>]
    static member FromTimeSpan(timeSpan: TS) = TimeOnlyHelpers.OfTimeSpan(As timeSpan, "ticks")

    [<Inline>]
    static member FromDateTime(dt: D) : System.TimeOnly = As (DateTimeHelpers.TimePortion(As dt))

    [<Inline "$this">]
    member this.ToTimeSpan() = X<TS>

    [<Inline>]
    member this.Add(value: TS) = TimeOnlyHelpers.Wrap (As<float> this + As<float> value)

    [<Inline>]
    member this.AddHours(value: float) = TimeOnlyHelpers.Wrap (As<float> this + value * 36E5)

    [<Inline>]
    member this.AddMinutes(value: float) = TimeOnlyHelpers.Wrap (As<float> this + value * 6E4)

    [<Inline>]
    member this.IsBetween(start: System.TimeOnly, ``end``: System.TimeOnly) = TimeOnlyHelpers.IsBetween(As this, start, ``end``)

    [<Inline>]
    static member Parse(s: string) : System.TimeOnly = TimeOnlyHelpers.Parse s

    [<Inline>]
    static member TryParse(s: string, [<Out>] res: byref<System.TimeOnly>) : bool = TimeOnlyHelpers.TryParse(s, &res)

    [<Inline>]
    override this.ToString() : string = WebSharper.Formatting.FormatTimeOnly (As this)

    [<Inline>]
    member this.ToString(format: string) : string = TimeOnlyHelpers.Format (As this) format

    [<Inline>]
    member this.ToShortTimeString() : string = WebSharper.Formatting.FormatTimeOnly (As this)

    [<Inline>]
    member this.ToLongTimeString() : string = TimeOnlyHelpers.Format (As this) "T"

    [<Inline>]
    member this.CompareTo(t: System.TimeOnly) = Unchecked.compare (this :> obj) (t :> obj)

    [<Inline "$this == $t">]
    member this.Equals(t: System.TimeOnly) = X<bool>

    [<Inline>]
    static member (-) (a: System.TimeOnly, b: System.TimeOnly) : TS = As (TimeOnlyHelpers.Wrap (As<float> a - As<float> b))

    [<Inline "$a == $b">]
    static member op_Equality (a: System.TimeOnly, b: System.TimeOnly) = X<bool>
    [<Inline "$a != $b">]
    static member op_Inequality (a: System.TimeOnly, b: System.TimeOnly) = X<bool>
    [<Inline "$a < $b">]
    static member op_LessThan (a: System.TimeOnly, b: System.TimeOnly) = X<bool>
    [<Inline "$a > $b">]
    static member op_GreaterThan (a: System.TimeOnly, b: System.TimeOnly) = X<bool>
    [<Inline "$a <= $b">]
    static member op_LessThanOrEqual (a: System.TimeOnly, b: System.TimeOnly) = X<bool>
    [<Inline "$a >= $b">]
    static member op_GreaterThanOrEqual (a: System.TimeOnly, b: System.TimeOnly) = X<bool>
