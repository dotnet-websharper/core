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

module WebSharper.Tests.Double

open WebSharper
open WebSharper.Testing
module R = WebSharper.Testing.RandomValues
type private D = System.Double

[<JavaScript>]
let Tests =
    TestCategory "Double" {

        Test "Double.IsInfinity" {
            isTrue (D.IsInfinity infinity)
            isFalse (D.IsInfinity 0.)
        }

        Test "Double.IsNaN" {
            isTrue (D.IsNaN nan)
            isFalse (D.IsNaN 0.)
        }

        Test "Double.IsNegativeInfinity" {
            isFalse (D.IsNegativeInfinity infinity)
            isTrue (D.IsNegativeInfinity -infinity)
            isFalse (D.IsNegativeInfinity 0.)
        }

        Test "Double.IsPositiveInfinity" {
            isTrue (D.IsPositiveInfinity infinity)
            isFalse (D.IsPositiveInfinity -infinity)
            isFalse (D.IsPositiveInfinity 0.)
        }

        Test "Double.Parse" {
            equal (D.Parse "1.5E3") 1.5E3
            raises (D.Parse "abc")
            equal (System.Single.Parse "2.5") 2.5f
            raises (System.Single.Parse "abc")
            equal (try D.Parse "abc" |> ignore; "" with :? System.FormatException -> "FormatException") "FormatException"
        }

        Test "#1704 Parsing like .NET" {
            let parse (s: string) =
                try string (D.Parse s) with e -> e.Message
            equal (parse "x") "The input string 'x' was not in a correct format."
            equal (parse "") "The input string '' was not in a correct format."
            equal (parse " ") "The input string ' ' was not in a correct format."
            equal (parse "0x10") "The input string '0x10' was not in a correct format."
            equal (parse "1.5x") "The input string '1.5x' was not in a correct format."
            equal (parse " +1,234.5e1 ") "12345"
            equal (parse "-.5") "-0.5"
            equal (parse "5.") "5"
            equal (parse "-Infinity") "-Infinity"
            equal (parse "NaN") "NaN"
            raises (D.Parse null)
            raises (float "x")
            raises (float32 "")
            raises (System.Convert.ToDouble "x")
            let tryParse (s: string) = D.TryParse s
            equal (tryParse "2.5") (true, 2.5)
            equal (tryParse "") (false, 0.)
            equal (tryParse null) (false, 0.)
            equal (System.Single.TryParse "2.5") (true, 2.5f)
        }

        Test "#1704 Parsing integers like .NET" {
            equal (System.Int32.TryParse "") (false, 0)
            equal (System.Int32.TryParse "1.0") (false, 0)
            equal (System.Int32.TryParse "1e3") (false, 0)
            equal (System.Int32.TryParse "0x10") (false, 0)
            equal (System.Int32.TryParse " +12 ") (true, 12)
            equal (System.Int64.TryParse "") (false, 0L)
            equal (System.Int64.TryParse "+12") (true, 12L)
            equal (System.Int64.Parse "-12") -12L
            raises (System.Int32.Parse " ")
            raises (System.Int64.Parse "x")
            raises (bigint.Parse "")
            equal (bigint.Parse "+12") 12I
            equal (int64 " -0x10 ") -16L
            raises (int64 "x")
        }

    }
