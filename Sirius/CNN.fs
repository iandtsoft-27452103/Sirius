module CNN
open System
open Microsoft.ML.OnnxRuntime
open Microsoft.ML.OnnxRuntime.Tensors

let options = new SessionOptions()
options.AppendExecutionProvider_CUDA(0)
let model = new InferenceSession("model.onnx", options)
let model_value = new InferenceSession("model_value.onnx", options)

// Copilot先生に質問して修正した。
let ExecNPolicy(inputName: string) (inputData: float32[]) (batchSize: int)=
    let tensor = DenseTensor<float32>(inputData, ReadOnlySpan<int>([| batchSize; 105; 9 ; 9 |]))
    let inputs = [ NamedOnnxValue.CreateFromTensor(inputName, tensor) ]
    model.Run(inputs)

let ExecNValue(inputName: string) (inputData: float32[]) (batchSize: int)=
    let tensor = DenseTensor<float32>(inputData, ReadOnlySpan<int>([| batchSize; 105; 9 ; 9 |]))
    let inputs = [ NamedOnnxValue.CreateFromTensor(inputName, tensor) ]
    model_value.Run(inputs)
