// For more information see https://aka.ms/fsharp-console-apps
// printfn "Hello from F#"
open System.Numerics

[<EntryPoint>]
let main argv =
    if argv.Length > 0 then
        printfn "Hello, %s!" argv.[0]
    else
        printfn "Hello, world!"

    let mode = int32(argv.[0])
    let analyze_file_name = argv.[1]
    let match_date = argv.[2]
    let match_name = argv.[3]
    let black_player = argv.[4]
    let white_player = argv.[5]
    //let s = a.ToString()
    //let x = b
    //let ss = b.ToString()
    //let c = b
    let mutable d = BigInteger(1)
    let mutable e = BigInteger(3)
    let mutable f = System.UInt128(10UL, 0UL)
    let aa = ABB_File_Mask_Ex[0]
    //let func (dd: bigint, ddd: bigint) y: bigint = ddd <<< dd:bigint
    //let lsh x y = y <<< x
    //let lsh (x: System.UInt128) y = x + y
    //let lsh (x: BigInteger) y = 1 <<< x
    //let x = lsh 10 1
    //let x = lsh 81 1
    let shiftLeft = d <<< 81
    let shiftLeft2 = f <<< 1
    //d <- System.UInt128((uint64)1, (uint64)1)
    Array.iter (fun x -> printfn "%A" x) [| 1; 2; 3 |]
    let e = [| System.UInt128((uint64)0,(uint64)1); System.UInt128((uint64)0,(uint64)2); System.UInt128((uint64)0,(uint64)3) |]
    //printf "Hello %s" (a.ToString())
    //printf "%s" (Common.b.ToString())
    let aaaaa = ABB_Mask[80]
    let aaaab = ABB_Mask[79]
    let ccccc = ABB_Lance_Mask_Ex[0,0]
    let color = int Color.Black
    let flip = 1 ^^^ color
    let aaadcd = BB_Black_Position
    let lmk = BB_Lance_Mask
    let aass = ABB_Stomach_Attacks
    let a2up = ABB_2Up_Attacks
    let y = ABB_3Up_Attacks
    let z = ABB_2Up_3Sq_Attacks
    let ace = Square(System.UInt128.Parse("4"))
    let m_init = Move.Init()
    let test_from = uint32(10 <<< 7)
    let after_test_from = Move.From(test_from)
    let abb_mask = ABB_Mask
    let mutable bt: BoardTree = Board.Init()
    let mutable str_csa = "7776FU"
    let move = CSA.CSA2Move(bt, str_csa)
    let records = IO.ReadRecords("test_records.txt")
    let bt2: BoardTree ref = bt |> ref
    let bbb = Board.Do(bt2, uint32(0), 0)
    let result = Array.tryFind (fun x -> x = "s") Set_Empty_Num
    let aaccs = Int_Empty_Num["1"]
    let tekitou = System.UInt128()
    let mutable tekitou2:uint32[] = Array.zeroCreate 10
    tekitou2.SetValue(1u, tekitou2.Length - 1)
    let bb_occupied = bt.BB_Occupied.[0] ||| bt.BB_Occupied.[1]
    let bb_empty = bb_occupied ^^^ System.UInt128.MaxValue &&& BB_Full
    let x = 3*3
    let aaaaa = ABB_Diag1_Attacks[0][System.UInt128()]
    let bbbbb = AddBehindAttacks(System.UInt128(), 1, 76)
    InitKKPIndex()
    let mlwk = MakeListWithKKP(bt)
    let list:List<int> = [1; 2; 3; 4; 5]
    let x = List.findIndex(fun x -> x = 3) list
    let aaaaa:int = int(PieceList.[0])
    //let aa = Test2.Test100()
    //let aaaaaaaa = CNN.model
    //let a = TestUnDoMove()
    //TrainDeep.TrainPolicy(0, true, true, 64)
    if mode = 0 then
        TrainDeep.PredictPolicy(analyze_file_name, match_date, match_name, black_player, white_player)
    elif mode = 1 then
        Analyze.AnalyzeWithPolicyNetwork(analyze_file_name, match_date, match_name, black_player, white_player)
    //System.IO.File.WriteAllText("debug_log.txt", "野澤大志ブランドン")
    //System.IO.File.AppendAllText("debug_log.txt", "野澤大志ブランドン\n")
    //let a = Test.TestMate1Ply2();

    //let iret_t = Test.TestDoMove()
    //let iret_t = Test.TestUnDoMove()
    //let iret_t = Test.TestGenDrop()
    //let iret_t = Test.TestGenNoCap()
    //let iret_t = Test.TestGenCap()
    //let iret_t = Test.TestGenEvasion()
    //let iret_t = Test.TestGenCheck()
    //let iret_t = Test.TestEvalDiff()

    //let iret_t = Test.TestGenCheck3()
    //let iret_t = Test.TestGenCheck4()

    //let iret_t = Test.TestMate()

    //let iret_t = Test.TestUnDoCap()
    // ※ CurrentHashの更新処理にバグがある。=> 直したつもり
    //let iret_t = Test.TestRepetition()

    // ToDo: IsMoveValidを追加しよう。
    //Analyze.AnalyzeWithPolicyNetwork("20220403_nhk_hai.txt", "2022/04/03", "第70回NHK杯1回戦", "木村一基九段", "黒田尭之五段")
    0 // プログラムの終了コード