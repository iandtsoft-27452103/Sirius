[<AutoOpen>]
module Mate

open System.Collections.Generic

let mutable move_cur:uint32[] = Array.init Max_Ply (fun i -> uint32(0))
let mutable mate_proc = Array.empty<uint32 array>
let mutable no_mate_proc = Array.empty<uint32 array>
let mutable mate_array = Array.init Max_Ply (fun i -> false)
let mutable first_move:uint32 = 0u
let mutable second_move:uint32 = 0u
let mutable max_ply = 0
let mutable is_abort = false
let mutable is_mate_root = false
let mutable bt:BoardTree = Board.Init()
let mutable str_sfen = ""
let mutable RootCheckMoves:uint32[] = Array.empty
let mutable root_str_pv = ""
let mutable mate_length = 0
// デバッグ用の変数
let mutable debug_number = 0
//mate_proc <- Array.append mate_proc [| [|1; 2|] |]
//mate_proc <- Array.append mate_proc [| [|3; 4; 5|] |]

let VerifyBoard(bt0: BoardTree, bt1: BoardTree) = 
    for i in 0.. Square_NB - 1 do
        if bt0.Board[i] <> bt1.Board[i] then
            printfn "Error in Board"
            let s = string(i)
            printfn "%s" s
    for i in 1.. 15 do
        if bt0.BB_Piece[0, i] <> bt1.BB_Piece[0, i] then
            printfn "color = black"
            printfn "Error in BB_Piece"
            let s = string(i)
            printfn "%s" s
    for i in 1.. 15 do
        if bt0.BB_Piece[1, i] <> bt1.BB_Piece[1, i] then
            printfn "color = white"
            printfn "Error in BB_Piece"
            let s = string(i)
            printfn "%s" s 

    if bt0.BB_Occupied[0] <> bt1.BB_Occupied[0] then
        printfn "colof = black"
        printfn "Error in BB_Occupied"

    if bt0.BB_Occupied[1] <> bt1.BB_Occupied[1] then
        printfn "colof = white"
        printfn "Error in BB_Occupied"

    if bt0.SQ_King[0] <> bt1.SQ_King[0] then
        printfn "colof = black"
        printfn "Error in SQ_King"

    if bt0.SQ_King[1] <> bt1.SQ_King[1] then
        printfn "colof = white"
        printfn "Error in SQ_King"

    if bt0.Hand[0] <> bt1.Hand[0] then
        printfn "colof = black"
        printfn "Error in Hand"

    if bt0.Hand[1] <> bt1.Hand[1] then
        printfn "colof = white"
        printfn "Error in Hand"

    if bt0.RootColor <> bt1.RootColor then
        printfn "Error in RootColor"

    if bt0.CurrentHash <> bt1.CurrentHash then
        printfn "Error in CurrentHash"

    if bt0.PrevHash <> bt1.PrevHash then
        printfn "Error in PrevHash"

    if bt0.Ply <> bt1.Ply then
        printfn "Error in Ply"

let GenRootCheckMoves (bt: BoardTree, color: int) =
    RootCheckMoves <- Array.empty
    let mutable moves:uint32[] = Array.zeroCreate(256)
    let move_count = GenCheck(bt, color, ref moves)
    for move in moves do
        if move <> 0u then
            RootCheckMoves <- Array.append RootCheckMoves [|move|]

let rec MateSearch(bt:BoardTree ref, color:int, rest_depth:int, ply:int, mode:int):bool =
    if mode = 0 then
        let mutable is_mate = false
        let mutable local_check_moves:uint32[] = Array.zeroCreate(128)
        let mutable check_moves_count = 0

        if ply = 5 then
            let m1 = Move2CSA(move_cur[1])
            let m2 = Move2CSA(move_cur[2])
            let m3 = Move2CSA(move_cur[3])
            let m4 = Move2CSA(move_cur[4])
            let m5 = Move2CSA(move_cur[5])
            if m1 = "9997RY" && m2 = "8797OU" && m3 = "0096KI" then
                if bt.contents.BB_Piece[0, 15] = System.UInt128() then
                    printfn("aa")

        //let backup_bt = bt.contents

        if is_abort = false then
            if ply <> 1 then
                check_moves_count <- GenCheck(bt.contents, color, ref local_check_moves)
            else
                local_check_moves <- RootCheckMoves
                check_moves_count <- local_check_moves.Length
            if check_moves_count <> 0 then
                let mutable i = 0
                while i < check_moves_count && is_abort = false do
                    move_cur.[ply] <- local_check_moves.[i]
                    let backup_bt = bt.contents// バックアップ
                    let temp_bt = Do(ref bt.contents, move_cur.[ply], color)
                    bt.contents <- temp_bt.contents
                    if (IsAttacked(bt.contents, int(bt.contents.SQ_King[color]), color) <> System.UInt128()) then
                        let temp_bt = UnDo(ref bt.contents, move_cur.[ply], color)
                        bt.contents <- temp_bt.contents
                        //bt.contents <- backup_bt
                    else
                        let bk_bt = bt.contents
                        is_mate <- MateSearch(ref bt.contents, color ^^^ 1, rest_depth - 1, ply + 1, 1)
                        let temp_bt = UnDo(ref bt.contents, move_cur.[ply], color)
                        VerifyBoard(backup_bt, temp_bt.contents)
                        bt.contents <- temp_bt.contents
                        if is_abort = false && is_mate = true then
                            if Move.CapPiece(move_cur.[ply]) <> uint32(Piece.King) && Move.PieceType(move_cur.[ply]) <> uint32(Piece.Empty) then
                                let temp_bt = Do(ref bt.contents, move_cur.[ply], color)
                                bt.contents <- temp_bt.contents
                                if IsAttacked(bt.contents, int(bt.contents.SQ_King.[color ^^^ 1]), color ^^^ 1) <> System.UInt128() || IsAttacked(bt.contents, int(bt.contents.SQ_King.[color]), color) = System.UInt128() then
                                    if is_mate = true then
                                        if ply = max_ply then
                                            let mutable moves = Array.empty<uint32>
                                            for j in 0.. ply do
                                                moves <- Array.append moves [|move_cur.[j]|]
                                            mate_proc <- Array.append mate_proc [|Array.map uint32 moves|]
                                            is_abort <- false
                                            i <- check_moves_count // ループを抜ける
                                        else
                                            if mate_length = max_ply then
                                                i <- check_moves_count
                                            else
                                                if mate_length = ply then
                                                    mate_array[ply] <- true
                                                    i <- check_moves_count // 早詰みの場合
                                                else
                                                    let mutable mate_count = 0
                                                    for j in ply + 1 .. mate_length + 1 do
                                                        if mate_array[j] = true then
                                                            mate_count <- mate_count + 1
                                                    if mate_count = (mate_length - ply + 1) then
                                                        i <- check_moves_count
                                                    else
                                                        i <- i + 1

                                else
                                    is_mate <- false
                                let temp_bt2 = UnDo(ref bt.contents, move_cur[ply], color)
                                bt.contents <- temp_bt2.contents
                    i <- i + 1
        is_mate
    else
        let mutable is_mate = false
        let mutable local_evasion_moves:ResizeArray<uint32> = ResizeArray<uint32>()
        let mutable evasion_moves_count = 0
        let mutable mate_count = 0
        let mutable index = 0


        if ply = 4 then
            let m1 = Move2CSA(move_cur[1])
            let m2 = Move2CSA(move_cur[2])
            let m3 = Move2CSA(move_cur[3])
            let m4 = Move2CSA(move_cur[4])
            let m5 = Move2CSA(move_cur[5])
            if m1 = "1113RY" && m2 = "2313OU" && m3 = "0014KI" then
                printfn("good.")
        //let backup_bt = bt.contents

        if ply = 6 then
            let m1 = Move2CSA(move_cur[1])
            let m2 = Move2CSA(move_cur[2])
            let m3 = Move2CSA(move_cur[3])
            let m4 = Move2CSA(move_cur[4])
            let m5 = Move2CSA(move_cur[5])
            if m1 = "9997RY" && m2 = "8797OU" && m3 = "0096KI" then
                if bt.contents.BB_Piece[0, 15] = System.UInt128() then
                    printfn("aa")

        while index < 128 do
            local_evasion_moves.Add(0u)
            index <- index + 1
        if is_abort = false then
            // 王手を避ける手を生成する

            evasion_moves_count <- GenEvasion(ref bt.contents, color, ref local_evasion_moves)

            if ply = 4 then
                let m1 = Move2CSA(move_cur[1])
                let m2 = Move2CSA(move_cur[2])
                let m3 = Move2CSA(move_cur[3])
                let m4 = Move2CSA(move_cur[4])
                let m5 = Move2CSA(move_cur[5])
                if m1 = "9997RY" && m2 = "8797OU" && m3 = "0096KI" then
                    if bt.contents.BB_Piece[0, 15] = System.UInt128() then
                        let mutable a = 0
                        while a < local_evasion_moves.Count do
                            let sss = Move2CSA(local_evasion_moves.[a])
                            printfn "move = %s" sss
                            a <- a + 1
                        printfn "aa"

            // 残り深さが1で王手を避ける手が生成されたら詰みではない
            if rest_depth = 0 && evasion_moves_count > 0 then
                is_mate <- false
            else
                if evasion_moves_count = 0 then
                    is_mate <- true
                    mate_array[ply] <- true
                    mate_length <- ply - 1
                else
                    let mutable i = 0

                    if ply = 4 then
                        let m1 = Move2CSA(move_cur[1])
                        let m2 = Move2CSA(move_cur[2])
                        let m3 = Move2CSA(move_cur[3])
                        let m4 = Move2CSA(move_cur[4])
                        let m5 = Move2CSA(move_cur[5])
                        if m1 = "9997RY" && m2 = "8797OU" && m3 = "0096KI" && m4 = "9796OU"then // 9796OUは生成できないはず。バグ。
                            if bt.contents.BB_Piece[0, 15] = System.UInt128() then
                                let mutable a = 0
                                while a < local_evasion_moves.Count do
                                     let sss = Move2CSA(local_evasion_moves.[a])
                                     printfn "move = %s" sss
                                     a <- a + 1
                                printfn "aa"

                    while i < evasion_moves_count && is_abort = false do
                        move_cur.[ply] <- local_evasion_moves.[i]

                        if is_abort = false then

                            if ply = 2 then
                                let m1 = Move2CSA(move_cur[1])
                                let m2 = Move2CSA(move_cur[2])
                                let m3 = Move2CSA(move_cur[3])
                                let m4 = Move2CSA(move_cur[4])
                                let m5 = Move2CSA(move_cur[5])
                                if m1 = "1113RY" && m2 = "2313OU" then
                                    printfn("good.")

                            let temp_bt = Do(ref bt.contents, move_cur.[ply], color)
                            bt.contents <- temp_bt.contents
                            if IsAttacked(bt.contents, int(bt.contents.SQ_King.[color]), color) = System.UInt128() then
                                is_mate <- MateSearch(ref bt.contents, color ^^^ 1, rest_depth - 1, ply + 1, 0)

                                if ply = 2 then
                                    let m1 = Move2CSA(move_cur[1])
                                    let m2 = Move2CSA(move_cur[2])
                                    let m3 = Move2CSA(move_cur[3])
                                    let m4 = Move2CSA(move_cur[4])
                                    let m5 = Move2CSA(move_cur[5])
                                    if m1 = "1113RY" && m2 = "2313OU" then
                                        printfn("good.")

                                if ply = 4 then
                                    let m1 = Move2CSA(move_cur[1])
                                    let m2 = Move2CSA(move_cur[2])
                                    let m3 = Move2CSA(move_cur[3])
                                    let m4 = Move2CSA(move_cur[4])
                                    let m5 = Move2CSA(move_cur[5])
                                    if m1 = "9997RY" && m2 = "8797OU" && m3 = "0096KI" && m4 = "9796OU"then // bt.Board[36]に後手の歩がいるはずだが、先手の歩になっている。符号の反転漏れである。
                                        if bt.contents.BB_Piece[0, 15] = System.UInt128() then
                                            let mutable a = 0
                                            while a < local_evasion_moves.Count do
                                                let sss = Move2CSA(local_evasion_moves.[a])
                                                printfn "move = %s" sss
                                                a <- a + 1
                                            printfn "aa"

                                if is_mate = false then
                                   let mutable moves = Array.empty<uint32>
                                   for j in 0.. ply + 1 do
                                       moves <- Array.append moves [|move_cur.[j]|]
                                   no_mate_proc <- Array.append no_mate_proc [|Array.map uint32 moves|]
                                   is_mate <- false
                                   is_abort <- false
                                   mate_length <- 0
                                   i <- evasion_moves_count // ループを抜ける
                                else
                                    mate_count <- mate_count + 1
                                    if ply = max_ply then
                                        mate_length <- ply + 1
                                    i <- i + 1
                            else
                                i <- evasion_moves_count // ループを抜ける
                        let temp_bt2 = UnDo(ref bt.contents, move_cur.[ply], color)
                        bt.contents <- temp_bt2.contents
                        //i <- i + 1
                    if ply = 2 && mate_count = evasion_moves_count then
                        first_move <- move_cur.[1]
                        second_move <- move_cur.[2]
                        let sss = Move2CSA(first_move)
                        let ssss = Move2CSA(second_move)
                        is_mate <- true
        mate_array[ply] <- true
        is_mate// どの手を指しても詰みだった場合

let OutResult(rest_depth:int):string =
    let l = mate_proc
    let nl = no_mate_proc
    let mutable b = false
    let mutable color = 0
    let mutable str_pv = ""
    let str_color = [|"+"; "-"|]
    let idxes = List<int>()
    let mutable s = ""
    for i in 0 .. l.Length - 1 do
        s <- (i + 1).ToString() + " / " + l.Length.ToString()
        if i = 231 then
             let a = 0
             printfn "debug"
        printfn "%s" s
        //let mutable j = 0
        for j in 0 .. nl.Length - 1 do
        //while j < nl.Length do
            b <- false
            if j = 551 then
                 let a = 0
                 printfn "debug"
            let mutable k = 1
            while k <  nl[j].Length - 2 do
                let mutable m = l.[i].[k]
                let mutable n = nl.[j].[k]
                let a = Move2CSA(n)
                if l.[i].[k] <> nl.[j].[k] then
                    b <- true
                    k <- nl[j].Length
                k <- k + 1
            if b = false then
                idxes.Add(i)
            //if b = true then
            //    j <- nl.Length
            //else
                //j <- j + 1
        //if b = false then
            //idxes.Add(i)

    //let aaaaa = idxes[1220]

    // ToDo: ここにバグあり。要修正。
    for i in 0 .. l.Length - 1 do
        //let z = l[i].Length
        if idxes.Contains(i) = true then
            str_pv <- ""
            color <- int(bt.RootColor)
            for j in 1 .. l[i].Length - 1 do
                str_pv <- str_pv + str_color.[color]
                str_pv <- str_pv + Move2CSA(uint32(l.[i].[j]))
                if j <> rest_depth - 1 then
                    str_pv <- str_pv +  ", "
                color <- color ^^^ 1
    //let l2 = l.Length - 1
    //let l3 = l.[226]
    //for i in 1 .. l3.Length - 1 do
        //str_pv <- str_pv + str_color.[color]
        //str_pv <- str_pv + Move2CSA(uint32(l3.[i]))
        //if i <> rest_depth - 1 then
            //str_pv <- str_pv +  ", "
        //color <- color ^^^ 1
    str_pv

let DebugFunc() = 
    let mutable s = ""
    for i in 0 .. mate_proc.Length - 1 do
        s <- ""
        for j in 1 .. mate_proc.[i].Length - 1 do
             s <- s + Move2CSA(mate_proc.[i].[j]) + ", "
        s <- s + "\n"
        System.IO.File.AppendAllText("debug.txt", s, System.Text.Encoding.UTF8)
    for i in 0 .. no_mate_proc.Length - 1 do
        s <- ""
        for j in 1 .. no_mate_proc.[i].Length - 1 do
             s <- s + Move2CSA(no_mate_proc.[i].[j]) + ", "
        s <- s + "\n"
        System.IO.File.AppendAllText("debug2.txt", s, System.Text.Encoding.UTF8)

let MateSearchWrapper(depth_max:int):bool = 
    let mutable rest_depth = 1
    while rest_depth <= depth_max do
        max_ply <- rest_depth
        move_cur <- Array.init Max_Ply (fun i -> uint32(0))
        for i in 0 .. Max_Ply - 1 do
            move_cur.[i] <- uint32(0)
        is_mate_root <- false
        is_abort <- false
        first_move <- 0u
        second_move <- 0u

        bt <- SFEN.ToBoard(str_sfen)

        GenRootCheckMoves(bt, int(bt.RootColor))
        is_mate_root <- MateSearch(ref bt, int(bt.RootColor), rest_depth, 1, 0)

        if is_mate_root = true then
            rest_depth <- depth_max + 1
        elif is_abort = true then
            is_mate_root <- false
            rest_depth <- depth_max + 1
        else   
            rest_depth <- rest_depth + 2
    if is_mate_root = true then
        let str_mate_pv = OutResult(rest_depth)
        printfn "詰み手順: %s" str_mate_pv
        DebugFunc()
    is_mate_root