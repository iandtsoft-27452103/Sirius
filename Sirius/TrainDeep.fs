module TrainDeep
open System
open TorchSharp
//open type TorchSharp.torch
open type TorchSharp.torch.nn
open type TorchSharp.torch.Tensor

// This function is very slow, so you had better not use this.
let PositionAlloc(records:Record[], record_count:int):Position[] =
    let mutable positions:Position[] = Array.empty
    let mutable pos_num:uint64 = 0uL
    for i = 0 to record_count - 1 do
        let current_record = records.[i]
        let limit = current_record.str_moves.Length
        printfn "Record %d: limit %d" i limit
        for j = 0 to limit - 1 do
            let mutable pos: Position = Position()
            pos.position_number <- pos_num
            pos.record_number <- uint32(i)
            pos.ply <- uint16(j)
            positions <- Array.append positions [|pos|]
            pos_num <- pos_num + 1uL
    positions

let TrainPolicy(epoch_num:int, is_load_model:bool, is_load_optim:bool, batch_size:int) =
    let mutable bt: BoardTree = Board.Init()
    let file_number = System.Random().Next(0, 16)
    let records = IO.ReadRecords("records" + file_number.ToString() + ".txt")
    //let records = IO.ReadRecords("records0.txt")
    let record_count = records.Length
    let iteration_limit = 3000// change this later
        // Device selection (CPU or CUDA if available)
    let device = if torch.cuda.is_available() then torch.CUDA else torch.CPU
    let input_num = 105
    let middle_num = 256
    let output_num = 32

    // Training data: y = 2x + 1
    //let xTrain = torch.linspace(0.0, 10.0, 100, device=device).reshape([|100; 1|])
    //let yTrain = 2.0 * xTrain + 1.0

    // Define a simple linear model
    let input_layer = torch.nn.Conv2d(input_num, middle_num, 3, 1, 1, padding_mode = PaddingModes.Zeros, bias = true)
    let input_norm = torch.nn.BatchNorm2d(middle_num, eps=2e-05)
    let input_relu = torch.nn.ReLU(false)
    let conv1 = torch.nn.Conv2d(middle_num, middle_num, 3, 1, 1, padding_mode = PaddingModes.Zeros, bias = true)
    let norm1 = torch.nn.BatchNorm2d(middle_num, eps=2e-05)
    let relu1 = torch.nn.ReLU(false)
    let conv2 = torch.nn.Conv2d(middle_num, middle_num, 3, 1, 1, padding_mode = PaddingModes.Zeros, bias = true)
    let norm2 = torch.nn.BatchNorm2d(middle_num, eps=2e-05)
    let relu2 = torch.nn.ReLU(false)
    let conv3 = torch.nn.Conv2d(middle_num, middle_num, 3, 1, 1, padding_mode = PaddingModes.Zeros, bias = true)
    let norm3 = torch.nn.BatchNorm2d(middle_num, eps=2e-05)
    let relu3 = torch.nn.ReLU(false)
    let conv4 = torch.nn.Conv2d(middle_num, middle_num, 3, 1, 1, padding_mode = PaddingModes.Zeros, bias = true)
    let norm4 = torch.nn.BatchNorm2d(middle_num, eps=2e-05)
    let relu4 = torch.nn.ReLU(false)
    let conv5 = torch.nn.Conv2d(middle_num, middle_num, 3, 1, 1, padding_mode = PaddingModes.Zeros, bias = true)
    let norm5 = torch.nn.BatchNorm2d(middle_num, eps=2e-05)
    let relu5 = torch.nn.ReLU(false)
    let conv6 = torch.nn.Conv2d(middle_num, middle_num, 3, 1, 1, padding_mode = PaddingModes.Zeros, bias = true)
    let norm6 = torch.nn.BatchNorm2d(middle_num, eps=2e-05)
    let relu6 = torch.nn.ReLU(false)
    let conv7 = torch.nn.Conv2d(middle_num, middle_num, 3, 1, 1, padding_mode = PaddingModes.Zeros, bias = true)
    let norm7 = torch.nn.BatchNorm2d(middle_num, eps=2e-05)
    let relu7 = torch.nn.ReLU(false)
    let conv8 = torch.nn.Conv2d(middle_num, middle_num, 3, 1, 1, padding_mode = PaddingModes.Zeros, bias = true)
    let norm8 = torch.nn.BatchNorm2d(middle_num, eps=2e-05)
    let relu8 = torch.nn.ReLU(false)
    let conv9 = torch.nn.Conv2d(middle_num, middle_num, 3, 1, 1, padding_mode = PaddingModes.Zeros, bias = true)
    let norm9 = torch.nn.BatchNorm2d(middle_num, eps=2e-05)
    let relu9 = torch.nn.ReLU(false)
    let conv10 = torch.nn.Conv2d(middle_num, middle_num, 3, 1, 1, padding_mode = PaddingModes.Zeros, bias = true)
    let norm10 = torch.nn.BatchNorm2d(middle_num, eps=2e-05)
    let relu10 = torch.nn.ReLU(false)
    let conv11 = torch.nn.Conv2d(middle_num, middle_num, 3, 1, 1, padding_mode = PaddingModes.Zeros, bias = true)
    let norm11 = torch.nn.BatchNorm2d(middle_num, eps=2e-05)
    let relu11 = torch.nn.ReLU(false)
    let conv12 = torch.nn.Conv2d(middle_num, middle_num, 3, 1, 1, padding_mode = PaddingModes.Zeros, bias = true)
    let norm12 = torch.nn.BatchNorm2d(middle_num, eps=2e-05)
    let relu12 = torch.nn.ReLU(false)
    let output_layer = torch.nn.Conv2d(middle_num, output_num, 1, 1, 0, padding_mode = PaddingModes.Zeros, bias = true)
    //let model = Sequential(Linear(1, 1)).``to``(device)
    let model = Sequential(input_layer, input_norm, input_relu, conv1, norm1, relu1, conv2, norm2, relu2, conv3, norm3, relu3, conv4, norm4, relu4, conv5, norm5, relu5, conv6, norm6, relu6, conv7, norm7, relu7, conv8, norm8, relu8, conv9, norm9, relu9, conv10, norm10, relu10, conv11, norm11, relu11, conv12, norm12, relu12, output_layer).``to``(device)
    //let model = Sequential(input_layer, input_norm).``to``(device)

    if is_load_model then
        model.load("model.pth")|>ignore

    //model.train()

    // Loss function and optimizer
    let criterion = torch.nn.CrossEntropyLoss()
    //let optimizer = torch.optim.SGD(model.parameters(), learningRate = 0.003, momentum = 0.9, weight_decay = 0.0001, nesterov = true)
    let optimizer = torch.optim.Adagrad(model.parameters(), weight_decay = 0.0001);

    if is_load_optim then
        optimizer.load_state_dict("optimizer.pth")

    let mutable counter = 0
    for ith = 0 to iteration_limit - 1 do
        let mutable x = torch.zeros(size=(batch_size*105*81), device=device, dtype=torch.float32)
        let mutable t = torch.zeros(size=(batch_size*81), device=device, dtype=torch.long)
        x <- x.reshape([| int64(batch_size); 105L; 81L |])
        t <- t.reshape([| int64(batch_size); 81L |])
        for i = 0 to batch_size - 1 do
            let record_no = System.Random.Shared.Next(0, record_count - 1)
            let current_record = records.[record_no]
            let ply_no = System.Random.Shared.Next(0, int(current_record.ply) - 1)
            //let ply_no = 116
            let mutable color = 0
            bt <- Board.Clear()
            bt <- Board.Init()
            // ToDo: Add Batch Loop here
            for ply = 0 to ply_no - 1 do
                let move = CSA.CSA2Move(bt, current_record.str_moves.[ply])
                let result = Board.Do(ref bt, move, color)
                bt <- result.contents
                color <- color ^^^ 1
            let m = CSA.CSA2Move(bt, current_record.str_moves.[ply_no])
            let mutable x0 = torch.zeros(size=(105*81), device=device)
            //x0 <- x0.reshape([| 1L; 105L; 81L |])
            x0 <- x0.reshape([| 1L; 105L; 81L |])
            let mutable x1 = MakeInputFeature(ref bt, color, x0, 0)
            x1 <- x1.reshape([| 105L; 81L |])
            x[i] <- x1
            let mutable idirec = 0
            if int(From(m)) < Square_NB then
                idirec <- Adirec.[int(From(m)), int(To(m))]
            let mutable t1 = MakeOutputLabel(m, color, idirec)
            t1 <- t1.``to``(device)
            t[i] <- t1
        x <- x.reshape([|int64(batch_size); 105; 9L; 9L|])
        t <- t.reshape([|int64(batch_size); 9L; 9L|])
        let y = model.forward(x)
        let mutable loss = criterion.forward(y, t)
        //loss <- loss / float32(batch_size)
        model.train()
        optimizer.zero_grad()
        loss.backward()
        optimizer.step()|>ignore
        counter <- counter + 1
        if counter = 25 then
            counter <- 0
            printfn "ith: %d, loss: %f" (ith + 1) (float loss)


            
        //printfn "ith: %d, record_no: %d, ply_no: %d" ith record_no ply_no
    model.save("model.pth")|>ignore
    optimizer.save_state_dict("optimizer.pth")
    ()

let PredictPolicy(record_file_name: string, match_date: string, match_name: string, black_player: string, white_player: string) =
    let mutable sw = new System.IO.StreamWriter("analyze_result_policy2.txt")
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
    let record_count = records.Length
        // Device selection (CPU or CUDA if available)
    let device = if torch.cuda.is_available() then torch.CUDA else torch.CPU
    let input_num = 105
    let middle_num = 256
    let output_num = 32

    // Training data: y = 2x + 1
    //let xTrain = torch.linspace(0.0, 10.0, 100, device=device).reshape([|100; 1|])
    //let yTrain = 2.0 * xTrain + 1.0

    // Define a simple linear model
    let input_layer = torch.nn.Conv2d(input_num, middle_num, 3, 1, 1, padding_mode = PaddingModes.Zeros, bias = true)
    let input_norm = torch.nn.BatchNorm2d(middle_num, eps=2e-05)
    let input_relu = torch.nn.ReLU(false)
    let conv1 = torch.nn.Conv2d(middle_num, middle_num, 3, 1, 1, padding_mode = PaddingModes.Zeros, bias = true)
    let norm1 = torch.nn.BatchNorm2d(middle_num, eps=2e-05)
    let relu1 = torch.nn.ReLU(false)
    let conv2 = torch.nn.Conv2d(middle_num, middle_num, 3, 1, 1, padding_mode = PaddingModes.Zeros, bias = true)
    let norm2 = torch.nn.BatchNorm2d(middle_num, eps=2e-05)
    let relu2 = torch.nn.ReLU(false)
    let conv3 = torch.nn.Conv2d(middle_num, middle_num, 3, 1, 1, padding_mode = PaddingModes.Zeros, bias = true)
    let norm3 = torch.nn.BatchNorm2d(middle_num, eps=2e-05)
    let relu3 = torch.nn.ReLU(false)
    let conv4 = torch.nn.Conv2d(middle_num, middle_num, 3, 1, 1, padding_mode = PaddingModes.Zeros, bias = true)
    let norm4 = torch.nn.BatchNorm2d(middle_num, eps=2e-05)
    let relu4 = torch.nn.ReLU(false)
    let conv5 = torch.nn.Conv2d(middle_num, middle_num, 3, 1, 1, padding_mode = PaddingModes.Zeros, bias = true)
    let norm5 = torch.nn.BatchNorm2d(middle_num, eps=2e-05)
    let relu5 = torch.nn.ReLU(false)
    let conv6 = torch.nn.Conv2d(middle_num, middle_num, 3, 1, 1, padding_mode = PaddingModes.Zeros, bias = true)
    let norm6 = torch.nn.BatchNorm2d(middle_num, eps=2e-05)
    let relu6 = torch.nn.ReLU(false)
    let conv7 = torch.nn.Conv2d(middle_num, middle_num, 3, 1, 1, padding_mode = PaddingModes.Zeros, bias = true)
    let norm7 = torch.nn.BatchNorm2d(middle_num, eps=2e-05)
    let relu7 = torch.nn.ReLU(false)
    let conv8 = torch.nn.Conv2d(middle_num, middle_num, 3, 1, 1, padding_mode = PaddingModes.Zeros, bias = true)
    let norm8 = torch.nn.BatchNorm2d(middle_num, eps=2e-05)
    let relu8 = torch.nn.ReLU(false)
    let conv9 = torch.nn.Conv2d(middle_num, middle_num, 3, 1, 1, padding_mode = PaddingModes.Zeros, bias = true)
    let norm9 = torch.nn.BatchNorm2d(middle_num, eps=2e-05)
    let relu9 = torch.nn.ReLU(false)
    let conv10 = torch.nn.Conv2d(middle_num, middle_num, 3, 1, 1, padding_mode = PaddingModes.Zeros, bias = true)
    let norm10 = torch.nn.BatchNorm2d(middle_num, eps=2e-05)
    let relu10 = torch.nn.ReLU(false)
    let conv11 = torch.nn.Conv2d(middle_num, middle_num, 3, 1, 1, padding_mode = PaddingModes.Zeros, bias = true)
    let norm11 = torch.nn.BatchNorm2d(middle_num, eps=2e-05)
    let relu11 = torch.nn.ReLU(false)
    let conv12 = torch.nn.Conv2d(middle_num, middle_num, 3, 1, 1, padding_mode = PaddingModes.Zeros, bias = true)
    let norm12 = torch.nn.BatchNorm2d(middle_num, eps=2e-05)
    let relu12 = torch.nn.ReLU(false)
    let output_layer = torch.nn.Conv2d(middle_num, output_num, 1, 1, 0, padding_mode = PaddingModes.Zeros, bias = true)
    //let model = Sequential(Linear(1, 1)).``to``(device)
    let model = Sequential(input_layer, input_norm, input_relu, conv1, norm1, relu1, conv2, norm2, relu2, conv3, norm3, relu3, conv4, norm4, relu4, conv5, norm5, relu5, conv6, norm6, relu6, conv7, norm7, relu7, conv8, norm8, relu8, conv9, norm9, relu9, conv10, norm10, relu10, conv11, norm11, relu11, conv12, norm12, relu12, output_layer).``to``(device)
    //let model = Sequential(input_layer, input_norm).``to``(device)

    model.load("model.pth")|>ignore
    model.eval()

    let record = records.[0]
    let limit = records[0].str_moves.Length
    //let limit = 100
    let mutable color = 0
    let mutable move_count = 0
    let mutable acc_count = 0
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
    bt <- Board.Clear()
    bt <- Board.Init()
    for i in 0 .. limit - 1 do
        let mutable drop_moves: ResizeArray<uint32> = ResizeArray();
        let mutable nocap_moves: ResizeArray<uint32> = ResizeArray();
        let mutable cap_moves: ResizeArray<uint32> = ResizeArray();
        let mutable moves:ResizeArray<uint32> = ResizeArray<uint32>()
        let mutable scores:ResizeArray<float32> = ResizeArray<float32>()
        printfn "ply = %d" (i + 1)
        for j = 1 to 700 do
            drop_moves.Add(0u)
            nocap_moves.Add(0u)
            cap_moves.Add(0u)
            moves.Add(0u)
            scores.Add(0.0f)
        if IsAttacked(bt, int(bt.SQ_King.[color]), color) = System.UInt128() then
            let drop_move_count = GenDrop(bt , color, ref drop_moves)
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
        let move = CSA.CSA2Move(bt, record.str_moves.[i])
        let mutable x = torch.zeros(size=(105*81), device=device)
        x <- x.reshape([| 1L; 105L; 81L |])
        x <- MakeInputFeature(ref bt, color, x, 0)
        x <- x.reshape([| 1L; 105L; 9L; 9L |])
        let mutable y = model.forward(x)
        y <- y.reshape([| 32L; 81L |])
        let mutable teacher_score = 0.0f
        let mutable teacher_index = 0
        let mutable is_legal = false
        for j = 0 to move_count - 1 do
            let m = moves.[j]
            is_legal <- Valid.IsMoveValid(ref bt, m, color)
            let ito = Move.To(m)
            let mutable idirec = 0
            if int(From(m)) < Square_NB then
                idirec <- Adirec.[int(From(m)), int(To(m))]
            let t = MakeOutputDirec(m, color, idirec)
            let mutable score = y.[t, int(ito)].ToSingle()
            if is_legal = false then
                score <- -System.Single.MaxValue
            scores[j] <- float32(score)
            if m = move then
                teacher_score <- float32(score)
                teacher_index <- j
        //let mutable cnt = 0
        //for j = 0 to move_count - 1 do
            //let m = moves.[j]
            //if m <> move then
                //if scores.[j] > teacher_score then
                    //cnt <- cnt + 1
            //printfn "Move: %s, Score: %f" (Move2CSA(m)) (float score)
        i//f cnt = 0 then
            //printf "ply=%s\n" ((i+1).ToString())
            //printf "result=○\n"
            //acc_count <- acc_count + 1
        //else
            //printf "ply=%s\n" ((i+1).ToString())
            //printf "result=×\n"
        //let rank = cnt + 1
        //printf "rank=%s\n" (rank.ToString())*/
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
        let result = Board.Do(ref bt, move, color)
        bt <- result.contents
        color <- color ^^^ 1
    printfn "Accuracy: %f" (float acc_cnt / float limit)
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
    ()