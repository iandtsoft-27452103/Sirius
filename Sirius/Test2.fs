module Test2
open System
open Microsoft.ML.OnnxRuntime
open Microsoft.ML.OnnxRuntime.Tensors

let runOnnxModel (modelPath: string) (inputName: string) (inputData: float32[]) =
    try

        let options = new SessionOptions()
        options.AppendExecutionProvider_CUDA(0)

        use session = new InferenceSession(modelPath, options)

        // Create input tensor (example: 1D array)
        let tensor = DenseTensor<float32>(inputData, ReadOnlySpan<int>([| 1; 105; 9 ; 9 |]))
        let inputs = [ NamedOnnxValue.CreateFromTensor(inputName, tensor) ]

        // Run inference
        use results = session.Run(inputs)

        // Extract output
        for result in results do
            printfn "Output %s: %A" result.Name (result.AsTensor<float32>().ToDenseTensor)
    with
    | ex -> printfn "Error: %s" ex.Message

let Test100() = 
    let modelPath = "model.onnx"
    let n = 105*81
    let inputName = "input" // Must match the model's input name
    let inputData = [| for i in 1 .. n -> float32 i |]
    runOnnxModel modelPath inputName inputData