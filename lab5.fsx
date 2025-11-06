let add (x: float) (y: float) : float = x + y
let subtract (x: float) (y: float) : float = x - y
let multiply (x: float) (y: float) : float = x * y
let divide (x: float) (y: float) : float = x / y

let add5 = add 5.0
let subFrom10 = subtract 10.0
let mulBy2 = multiply 2.0

let divideBy2 (x: float) = divide x 2.0
let makeDividerBy (k: float) = fun (x: float) -> divide x k
let divideBy10 = makeDividerBy 10.0

let rec factorialRecursive (n: int) : int =
    if n < 0 then invalidArg "n" "Факториал определён только для n >= 0"
    elif n = 0 || n = 1 then 1
    else n * factorialRecursive (n - 1)

let factorialTail (n: int) : int =
    if n < 0 then invalidArg "n" "Факториал определён только для n >= 0"
    else
        let rec loop current acc =
            if current <= 1 then acc
            else loop (current - 1) (acc * current)
        loop n 1

printfn "add 2 3 = %f" (add 2.0 3.0)
printfn "subtract 10 4 = %f" (subtract 10.0 4.0)
printfn "multiply 6 7 = %f" (multiply 6.0 7.0)
printfn "divide 7 2 = %f" (divide 7.0 2.0)
printfn "add5 10 = %f" (add5 10.0)
printfn "mulBy2 4 = %f" (mulBy2 4.0)
printfn "divideBy10 55 = %f" (divideBy10 55.0)
printfn "factorialRecursive 5 = %d" (factorialRecursive 5)
printfn "factorialTail 10 = %d" (factorialTail 10)
