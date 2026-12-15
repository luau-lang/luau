-- Neural network layers: Dense and Conv1D

local tensorMod = require("./tensor")
local Tensor = tensorMod.Tensor

export type DenseLayer = {
    weights: tensorMod.Tensor,
    bias: tensorMod.Tensor,
    dWeights: tensorMod.Tensor,
    dBias: tensorMod.Tensor,
    input: tensorMod.Tensor?,
    mW: tensorMod.Tensor,
    vW: tensorMod.Tensor,
    mB: tensorMod.Tensor,
    vB: tensorMod.Tensor,
    inputSize: number,
    outputSize: number,
}

export type Conv1DLayer = {
    filters: {tensorMod.Tensor},
    biases: {number},
    dFilters: {tensorMod.Tensor},
    dBiases: {number},
    input: tensorMod.Tensor?,
    mF: {tensorMod.Tensor},
    vF: {tensorMod.Tensor},
    mB: {number},
    vB: {number},
    numFilters: number,
    kernelSize: number,
    inputChannels: number,
}

local function createDense(inputSize: number, outputSize: number, seed: number): (DenseLayer, number)
    local scale = math.sqrt(2.0 / inputSize)
    local weights, newSeed = Tensor.randomNormal(inputSize, outputSize, seed, scale)
    local bias = Tensor(1, outputSize)
    return {
        weights = weights,
        bias = bias,
        dWeights = Tensor(inputSize, outputSize),
        dBias = Tensor(1, outputSize),
        input = nil,
        mW = Tensor(inputSize, outputSize),
        vW = Tensor(inputSize, outputSize),
        mB = Tensor(1, outputSize),
        vB = Tensor(1, outputSize),
        inputSize = inputSize,
        outputSize = outputSize,
    }, newSeed
end

local function createConv1D(inputChannels: number, numFilters: number, kernelSize: number, seed: number): (Conv1DLayer, number)
    local scale = math.sqrt(2.0 / (inputChannels * kernelSize))
    local filters = {}
    local mF = {}
    local vF = {}
    for f = 1, numFilters do
        local w
        w, seed = Tensor.randomNormal(inputChannels, kernelSize, seed, scale)
        filters[f] = w
        mF[f] = Tensor(inputChannels, kernelSize)
        vF[f] = Tensor(inputChannels, kernelSize)
    end
    local biases = table.create(numFilters, 0)
    local dBiases = table.create(numFilters, 0)
    local mB = table.create(numFilters, 0)
    local vB = table.create(numFilters, 0)
    local dFilters = {}
    for f = 1, numFilters do
        dFilters[f] = Tensor(inputChannels, kernelSize)
    end
    return {
        filters = filters,
        biases = biases,
        dFilters = dFilters,
        dBiases = dBiases,
        input = nil,
        mF = mF,
        vF = vF,
        mB = mB,
        vB = vB,
        numFilters = numFilters,
        kernelSize = kernelSize,
        inputChannels = inputChannels,
    }, seed
end

local function denseForward(layer: DenseLayer, input: tensorMod.Tensor): tensorMod.Tensor
    layer.input = input
    local output = Tensor.matmul(input, layer.weights)
    return output:addBias(layer.bias)
end

local function denseBackward(layer: DenseLayer, gradOutput: tensorMod.Tensor): tensorMod.Tensor
    local input = layer.input :: tensorMod.Tensor
    layer.dWeights = Tensor.matmul(input:transpose(), gradOutput)
    layer.dBias = gradOutput:sumRows()
    return Tensor.matmul(gradOutput, layer.weights:transpose())
end

local function conv1DForward(layer: Conv1DLayer, input: tensorMod.Tensor): tensorMod.Tensor
    layer.input = input
    local batchSize = input.rows
    local inputLen = math.floor(input.cols / layer.inputChannels)
    local outputLen = inputLen - layer.kernelSize + 1
    local output = Tensor(batchSize, outputLen * layer.numFilters)

    for b = 1, batchSize do
        for f = 1, layer.numFilters do
            local filter = layer.filters[f]
            for i = 1, outputLen do
                local sum = layer.biases[f]
                for c = 1, layer.inputChannels do
                    for k = 1, layer.kernelSize do
                        local inputIdx = (b - 1) * input.cols + (i + k - 2) * layer.inputChannels + c
                        local filterIdx = (c - 1) * layer.kernelSize + k
                        sum += input.data[inputIdx] * filter.data[filterIdx]
                    end
                end
                local outIdx = (b - 1) * output.cols + (i - 1) * layer.numFilters + f
                output.data[outIdx] = sum
            end
        end
    end
    return output
end

local function conv1DBackward(layer: Conv1DLayer, gradOutput: tensorMod.Tensor): tensorMod.Tensor
    local input = layer.input :: tensorMod.Tensor
    local batchSize = input.rows
    local inputLen = math.floor(input.cols / layer.inputChannels)
    local outputLen = inputLen - layer.kernelSize + 1
    local gradInput = Tensor(batchSize, input.cols)

    for f = 1, layer.numFilters do
        layer.dFilters[f]:fill(0)
        layer.dBiases[f] = 0
    end

    for b = 1, batchSize do
        for f = 1, layer.numFilters do
            local filter = layer.filters[f]
            for i = 1, outputLen do
                local gradIdx = (b - 1) * gradOutput.cols + (i - 1) * layer.numFilters + f
                local g = gradOutput.data[gradIdx]
                layer.dBiases[f] += g
                for c = 1, layer.inputChannels do
                    for k = 1, layer.kernelSize do
                        local inputIdx = (b - 1) * input.cols + (i + k - 2) * layer.inputChannels + c
                        local filterIdx = (c - 1) * layer.kernelSize + k
                        layer.dFilters[f].data[filterIdx] += g * input.data[inputIdx]
                        gradInput.data[inputIdx] += g * filter.data[filterIdx]
                    end
                end
            end
        end
    end
    return gradInput
end

return {
    createDense = createDense,
    createConv1D = createConv1D,
    denseForward = denseForward,
    denseBackward = denseBackward,
    conv1DForward = conv1DForward,
    conv1DBackward = conv1DBackward,
}
