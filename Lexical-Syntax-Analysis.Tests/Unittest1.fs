module Tests

open Xunit
open Lexical_Syntax_Analysis

module Tests =
    [<Fact>]
    let ``Addition Test`` () =
        a 10
        let result = 2 + 3
        Assert.Equal(5, result)

    [<Fact>]
    let ``Multiplication Test`` () =
        let result = 2 * 3
        Assert.Equal(6, result)