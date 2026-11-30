module Analyze
open System.IO

let AnalyzeWithPolicyNetwork(record_file_name: string, match_date: string, match_name: string, black_player: string, white_player: string) = 
    let mutable sw = new System.IO.StreamWriter("analyze_result_policy.txt")
    sw.WriteLine("対局日：" + match_date)
    sw.WriteLine()
    sw.WriteLine("棋戦名：" + match_name)
    sw.WriteLine()
    sw.WriteLine("先手：" + black_player)
    sw.WriteLine()
    sw.WriteLine("後手：" + white_player)
    sw.WriteLine()

    let mutable bt: BoardTree = Board.Init()
    let records = IO.ReadRecords(record_file_name)
    let record = records.[0]
    let limit = records[0].str_moves.Length
    let l0 = limit / 2
    let mutable b_denomi = l0
    let w_denomi = l0
    let l1 = l0 * 2
    if l1 <> limit then
        b_denomi <- b_denomi + 1
    //let limit = 100
    let mutable color = 0
    let mutable acc_cnt = 0
    let mutable b_acc_cnt = 0
    let mutable w_acc_cnt = 0
    let mutable str_out = ""
    for i in 0 .. limit - 1 do
        let move = CSA.CSA2Move(bt, record.str_moves.[i])
        let ft_array = Array.init 8505 (fun i -> 0.0f)
        let ft = MakeInputFeature2(ref bt, color, ft_array)
        let result_policy = CNN.ExecNPolicy("input") ft 1
        printfn "ply = %d" (i + 1)
        let mutable drop_moves: ResizeArray<uint32> = ResizeArray();
        let mutable nocap_moves: ResizeArray<uint32> = ResizeArray();
        let mutable cap_moves: ResizeArray<uint32> = ResizeArray();
        let mutable moves: ResizeArray<uint32> = ResizeArray();
        let mutable scores:ResizeArray<float32> = ResizeArray<float32>()
        for j in 0 .. Moves_Max - 1 do
            drop_moves.Add(0u)
            nocap_moves.Add(0u)
            cap_moves.Add(0u)
            moves.Add(0u)
            scores.Add(0.0f)
        let mutable move_count = 0
        if (IsAttacked(bt, int(bt.SQ_King[color]), color) = System.UInt128()) then
            let drop_move_count =  GenDrop(bt, color, ref drop_moves)
            let nocap_move_count = GenNoCap(bt, color, ref nocap_moves)
            let cap_move_count = GenCap(bt, color, ref cap_moves)
            move_count <- drop_move_count + nocap_move_count + cap_move_count
            for j = 0 to drop_move_count - 1 do
                moves.[j] <- drop_moves.[j]
            for j = 0 to nocap_move_count - 1 do
                moves.[j + drop_move_count] <- nocap_moves.[j]
            for j = 0 to cap_move_count - 1 do
                moves.[j + drop_move_count + nocap_move_count] <- cap_moves.[j]
            printfn "not in check"
            printfn "move_count: %d" move_count
        else
            move_count <- GenEvasion(ref bt, color, ref moves)
            printfn "in check"
            printfn "move_count: %d" move_count
        let mutable teacher_score = 0.0f
        let mutable teacher_index = 0
        let mutable is_legal = false
        //let bt_backup = bt
        for j = 0 to move_count - 1 do
            let m = moves.[j]
            //let bt_backup = bt
            is_legal <- Valid.IsMoveValid(ref bt, m, color)
            //bt <- bt_backup
            let ito = Move.To(m)
            let mutable idirec = 0
            if int(From(m)) < Square_NB then
                idirec <- Adirec.[int(From(m)), int(To(m))]
            let t = MakeOutputDirec(m, color, idirec)
            let index = int(t * Square_NB + int(ito))
            let mutable score = result_policy.Item(0).AsTensor<float32>().GetValue(index)
            if is_legal = false then
                score <- -System.Single.MaxValue
            scores[j] <- float32(score)
            if m = move then
                teacher_score <- float32(score)
                teacher_index <- j
        //bt <- bt_backup
        let scores_array = scores.ToArray()
        let max_score = Array.max scores_array
        let max_index = Array.findIndex (fun x -> x = max_score) scores_array
        let mutable is_hit = false
        let str_predicted_move = CSA.Move2CSA(moves.[max_index])
        if teacher_index = max_index then
            printfn "result= ○"
            is_hit <- true
            acc_cnt <- acc_cnt + 1
            if color = 0 then
                b_acc_cnt <- b_acc_cnt + 1
            else
                w_acc_cnt <- w_acc_cnt + 1
        else
            printfn "result= ×"
        str_out <- "ply=" + string(i + 1) + "   pro= "
        if color = 0 then
            str_out <- str_out + "+" + record.str_moves[i]
        else
            str_out <- str_out + "-" + record.str_moves[i]
        str_out <- str_out + ",   com= "
        if color = 0 then
            str_out <- str_out + "+" + str_predicted_move
        else
            str_out <- str_out + "-" + str_predicted_move
        str_out <- str_out + ",   "
        if is_hit then
            str_out <- str_out + "result= ○"
        else
            str_out <- str_out + "result= ×"

        sw.WriteLine(str_out)
        //str_out = "ply=1   pro= +2726FU,   com= +7776FU,   result= ×"

        let result = Board.Do(ref bt, move, color)
        bt <- result.contents
        color <- color ^^^ 1
    printfn "accuracy = %d / %d" acc_cnt limit
    sw.WriteLine()
    let b_accuracy = (float32(b_acc_cnt) / float32(b_denomi)) * 100.0f
    let b_accuracy = System.MathF.Round(b_accuracy, 2)
    str_out <- "先手一致率：" + string(b_acc_cnt) + " / " + string(b_denomi) + " " + string(b_accuracy) + "%"
    sw.WriteLine(str_out)
    sw.WriteLine()
    let w_accuracy = (float32(w_acc_cnt) / float32(w_denomi)) * 100.0f
    let w_accuracy = System.MathF.Round(w_accuracy, 2)
    str_out <- "後手一致率：" + string(w_acc_cnt) + " / " + string(w_denomi) + " " + string(w_accuracy) + "%"
    sw.WriteLine(str_out)
    sw.WriteLine()
    let total_accuracy = (float32(acc_cnt) / float32(limit)) * 100.0f
    let total_accuracy = System.MathF.Round(total_accuracy, 2)
    str_out <- "全体一致率：" + string(acc_cnt) + " / " + string(limit) + " " + string(total_accuracy) + "%"
    sw.WriteLine(str_out)
    sw.WriteLine()
    sw.WriteLine("解析エンジン名：Sirius Ver.1.0.0")
    sw.Close()