module TrapezoidBenesRouteControl #(
    parameter integer LANES = 128,
    parameter integer INDEX_WIDTH = $clog2(LANES),
    parameter integer STAGES = 2 * INDEX_WIDTH - 1,
    parameter integer CONTROL_WIDTH = LANES * STAGES
) (
    input wire clk,
    input wire reset,
    input wire startValid,
    output wire startReady,
    input wire [LANES-1:0] routeValid,
    input wire [LANES*INDEX_WIDTH-1:0] sourceIndices,
    output wire resultValid,
    input wire resultReady,
    output reg [CONTROL_WIDTH-1:0] controls,
    output reg routable,
    output reg [31:0] searchCycles,
    output reg [31:0] backtrackCount
);
    localparam integer DEPTH_WIDTH = (INDEX_WIDTH > 1) ? $clog2(INDEX_WIDTH) : 1;
    localparam integer BASE_WIDTH = $clog2(CONTROL_WIDTH + 1);
    typedef enum logic [3:0] {
        IDLE, INITIALIZE, COLOR_GRAPH, BUILD_CHILDREN, PUSH_LOWER,
        RETRY_ORIENTATION, RETURN_SUCCESS, RETURN_FAILURE, OUTPUT_RESULT
    } state_t;

    state_t state;
    reg [DEPTH_WIDTH-1:0] depth;
    reg [LANES-1:0] frameValid [0:INDEX_WIDTH-1];
    reg [LANES*INDEX_WIDTH-1:0] frameSources [0:INDEX_WIDTH-1];
    reg [BASE_WIDTH-1:0] frameBase [0:INDEX_WIDTH-1];
    reg [2:0] frameNode [0:INDEX_WIDTH-1];
    reg [LANES-1:0] assigned [0:INDEX_WIDTH-1];
    reg [LANES-1:0] expanded [0:INDEX_WIDTH-1];
    reg [LANES-1:0] baseColor [0:INDEX_WIDTH-1];
    reg [LANES*INDEX_WIDTH-1:0] componentIds [0:INDEX_WIDTH-1];
    reg [INDEX_WIDTH:0] componentCount [0:INDEX_WIDTH-1];
    reg [LANES-1:0] componentFlip [0:INDEX_WIDTH-1];
    reg [LANES-1:0] savedLowerValid [0:INDEX_WIDTH-1];
    reg [LANES*INDEX_WIDTH-1:0] savedLowerSources [0:INDEX_WIDTH-1];
    reg waitingLower [0:INDEX_WIDTH-1];
    reg speculativeOrientation [0:INDEX_WIDTH-1];
    reg [CONTROL_WIDTH-1:0] workingControls;

    logic [INDEX_WIDTH:0] width;
    logic [INDEX_WIDTH-1:0] subnetWidth;
    logic [BASE_WIDTH-1:0] subnetControlWidth;
    logic [INDEX_WIDTH-1:0] selectedVertex;
    logic [INDEX_WIDTH-1:0] sourceSelected;
    logic [INDEX_WIDTH-1:0] sourceOther;
    logic [INDEX_WIDTH-1:0] sourcePair;
    integer outputIndex;
    integer inputIndex;
    integer pairIndex;
    logic frontierFound;
    logic seedFound;
    logic graphConflict;
    logic invalidSource;
    logic [LANES-1:0] neighbours;
    logic [LANES-1:0] actualColor;
    logic [LANES-1:0] firstControls;
    logic [LANES-1:0] upperValid;
    logic [LANES-1:0] lowerValid;
    logic [LANES*INDEX_WIDTH-1:0] upperSources;
    logic [LANES*INDEX_WIDTH-1:0] lowerSources;
    logic [LANES-1:0] nextFlip;
    logic hasNextOrientation;
    logic [LANES-1:0] nextAssigned;
    logic [LANES-1:0] nextBaseColor;
    logic [LANES*INDEX_WIDTH-1:0] nextComponentIds;
    logic [11:0] base4Controls;
    logic base4Legal;
    logic frameSingleSource;
    logic [CONTROL_WIDTH-1:0] frameBroadcastControls;
    logic [CONTROL_WIDTH-1:0] frameControlMask;
    integer broadcastLane;
    integer broadcastLevel;
    logic [INDEX_WIDTH-1:0] broadcastSource;
    logic [INDEX_WIDTH:0] broadcastWidth;
    logic [INDEX_WIDTH-1:0] broadcastLocalSource;
    logic [BASE_WIDTH-1:0] broadcastBase;
    logic broadcastFound;
    logic fixedOrientationLegal;
    localparam logic [LANES-1:0] FIXED_COLOR = {LANES/2{2'b10}};

    generate if (LANES <= 16) begin : fixed_orientation
        integer requestLane;
        integer inputPair;
        logic [LANES-1:0] upperUsed;
        logic [LANES-1:0] lowerUsed;
        always_comb begin
            upperUsed = '0;
            lowerUsed = '0;
            for (requestLane = 0; requestLane < LANES; requestLane = requestLane + 1) begin
                if (requestLane < width && frameValid[depth][requestLane]) begin
                    if ((requestLane & 1) == 0)
                        upperUsed[frameSources[depth][requestLane*INDEX_WIDTH +: INDEX_WIDTH]] = 1'b1;
                    else
                        lowerUsed[frameSources[depth][requestLane*INDEX_WIDTH +: INDEX_WIDTH]] = 1'b1;
                end
            end
            fixedOrientationLegal = 1'b1;
            for (inputPair = 0; inputPair < LANES/2; inputPair = inputPair + 1) begin
                if ((upperUsed[2*inputPair] && upperUsed[2*inputPair+1]) ||
                    (lowerUsed[2*inputPair] && lowerUsed[2*inputPair+1]))
                    fixedOrientationLegal = 1'b0;
            end
        end
    end else begin : no_fixed_orientation
        assign fixedOrientationLegal = 1'b0;
    end endgenerate

    always_comb begin
        broadcastSource = 0;
        broadcastFound = 1'b0;
        for (broadcastLane = 0; broadcastLane < LANES; broadcastLane = broadcastLane + 1) begin
            if (broadcastLane < width && frameValid[depth][broadcastLane] && !broadcastFound) begin
                broadcastSource = frameSources[depth][broadcastLane*INDEX_WIDTH +: INDEX_WIDTH];
                broadcastFound = 1'b1;
            end
        end
        frameSingleSource = broadcastFound;
        for (broadcastLane = 0; broadcastLane < LANES; broadcastLane = broadcastLane + 1) begin
            if (broadcastLane < width && frameValid[depth][broadcastLane] &&
                frameSources[depth][broadcastLane*INDEX_WIDTH +: INDEX_WIDTH] != broadcastSource)
                frameSingleSource = 1'b0;
        end
        frameBroadcastControls = '0;
        broadcastWidth = 0;
        broadcastLocalSource = 0;
        broadcastBase = 0;
        for (broadcastLevel = 0; broadcastLevel < INDEX_WIDTH; broadcastLevel = broadcastLevel + 1) begin
            broadcastWidth = width >> broadcastLevel;
            broadcastLocalSource = broadcastSource >> broadcastLevel;
            broadcastBase = 2 * width - 2 * broadcastWidth;
            if (broadcastWidth > 2)
                frameBroadcastControls[broadcastBase+((BASE_WIDTH'(broadcastLocalSource) >> 1) << 1)] =
                    (broadcastLocalSource & 1) != 0;
            else if (broadcastWidth == 2) begin
                frameBroadcastControls[broadcastBase] = (broadcastLocalSource & 1) != 0;
                frameBroadcastControls[broadcastBase+1] = (broadcastLocalSource & 1) != 0;
            end
        end
        if (LANES == 16)
            frameControlMask = '0;
        else
            frameControlMask = {CONTROL_WIDTH{1'b1}} >>
                (CONTROL_WIDTH - width * (STAGES - 2 * depth));
    end

    generate if (LANES >= 4) begin : base_four
        wire [5:0] conflictEdges;
        wire [7:0] candidateAllowed;
        logic [3:0] selectedColor;
        integer candidate;
        integer firstControl;
        integer outputLane;
        logic [INDEX_WIDTH-1:0] sourceVertex;

        // Pair order: 01, 02, 03, 12, 13, 23. Each source comparison is shared.
        for (genvar vertex = 0; vertex < 4; vertex = vertex + 1) begin : edge_from
            for (genvar other = vertex + 1; other < 4; other = other + 1) begin : edge_to
                localparam integer EDGE = vertex * (7 - vertex) / 2 + other - vertex - 1;
                wire [INDEX_WIDTH-1:0] sourceA = frameSources[depth][vertex*INDEX_WIDTH +: INDEX_WIDTH];
                wire [INDEX_WIDTH-1:0] sourceB = frameSources[depth][other*INDEX_WIDTH +: INDEX_WIDTH];
                assign conflictEdges[EDGE] = frameValid[depth][vertex] && frameValid[depth][other] &&
                    ((((vertex ^ 1) == other) && sourceA != sourceB) ||
                     ((sourceA >> 1) == (sourceB >> 1) && sourceA[0] != sourceB[0]));
            end
        end

        // A legal coloring and its complement are both legal. The smallest
        // legal 4-bit coloring is therefore in 0..7, preserving old priority.
        for (genvar color = 0; color < 8; color = color + 1) begin : candidate_check
            localparam logic [5:0] SAME_COLOR_EDGES = {
                ((color >> 2) & 1) == ((color >> 3) & 1),
                ((color >> 1) & 1) == ((color >> 3) & 1),
                ((color >> 1) & 1) == ((color >> 2) & 1),
                ((color >> 0) & 1) == ((color >> 3) & 1),
                ((color >> 0) & 1) == ((color >> 2) & 1),
                ((color >> 0) & 1) == ((color >> 1) & 1)
            };
            assign candidateAllowed[color] = !(|(conflictEdges & SAME_COLOR_EDGES));
        end

        always_comb begin
            base4Controls = '0;
            base4Legal = 1'b0;
            selectedColor = '0;
            sourceVertex = 0;
            for (candidate = 0; candidate < 8; candidate = candidate + 1) begin
                if (candidateAllowed[candidate] && !base4Legal) begin
                    base4Legal = 1'b1;
                    selectedColor = 4'(candidate);
                end
            end
            // Decode only the selected coloring, rather than all candidates.
            if (base4Legal) begin
                base4Controls[11:8] = selectedColor;
                for (firstControl = 0; firstControl < 4; firstControl = firstControl + 1) begin
                    for (outputLane = 0; outputLane < 4; outputLane = outputLane + 1) begin
                        sourceVertex = frameSources[depth][outputLane*INDEX_WIDTH +: INDEX_WIDTH];
                        if (frameValid[depth][outputLane] &&
                            (sourceVertex >> 1) == INDEX_WIDTH'(firstControl >> 1) &&
                            selectedColor[outputLane] == ((firstControl & 1) != 0))
                            base4Controls[firstControl] = frameSources[depth][outputLane*INDEX_WIDTH];
                    end
                end
                for (outputLane = 0; outputLane < 4; outputLane = outputLane + 1) begin
                    if (frameValid[depth][outputLane]) begin
                        if (selectedColor[outputLane])
                            base4Controls[6+outputLane/2] = frameSources[depth][outputLane*INDEX_WIDTH+1];
                        else
                            base4Controls[4+outputLane/2] = frameSources[depth][outputLane*INDEX_WIDTH+1];
                    end
                end
            end
        end
    end else begin : no_base_four
        assign base4Controls = '0;
        assign base4Legal = 1'b0;
    end endgenerate

    assign startReady = state == IDLE;
    assign resultValid = state == OUTPUT_RESULT;

    generate if (LANES == 16) begin : small_layout
        always_comb begin
            width = '0;
            subnetWidth = '0;
            subnetControlWidth = '0;
            case (depth)
                0: begin width = 5'd16; subnetWidth = 4'd8; subnetControlWidth = 7'd40; end
                1: begin width = 5'd8; subnetWidth = 4'd4; subnetControlWidth = 7'd12; end
                2: begin width = 5'd4; subnetWidth = 4'd2; subnetControlWidth = 7'd2; end
                default: begin end
            endcase
        end
    end else begin : generic_layout
        always_comb begin
            width = (INDEX_WIDTH+1)'(LANES >> depth);
            subnetWidth = INDEX_WIDTH'(width >> 1);
            subnetControlWidth = BASE_WIDTH'(subnetWidth * (STAGES - 2 * depth - 2));
        end
    end endgenerate

    always_comb begin
        selectedVertex = 0;
        frontierFound = 1'b0;
        seedFound = 1'b0;
        invalidSource = (LANES == 16 && depth > 2);
        for (inputIndex = 0; inputIndex < LANES; inputIndex = inputIndex + 1) begin
            if (inputIndex < width && frameValid[depth][inputIndex]) begin
                if (int'(frameSources[depth][inputIndex*INDEX_WIDTH +: INDEX_WIDTH]) >= width)
                    invalidSource = 1'b1;
                if (!frontierFound && assigned[depth][inputIndex] &&
                    !expanded[depth][inputIndex]) begin
                    frontierFound = 1'b1;
                    selectedVertex = INDEX_WIDTH'(inputIndex);
                end
            end
        end
        if (!frontierFound) begin
            for (inputIndex = 0; inputIndex < LANES; inputIndex = inputIndex + 1) begin
                if (inputIndex < width && frameValid[depth][inputIndex] &&
                    !assigned[depth][inputIndex] && !seedFound) begin
                    seedFound = 1'b1;
                    selectedVertex = INDEX_WIDTH'(inputIndex);
                end
            end
        end

        sourceSelected = frameSources[depth][selectedVertex*INDEX_WIDTH +: INDEX_WIDTH];
        sourceOther = 0;
        sourcePair = 0;
        neighbours = '0;
        graphConflict = 1'b0;
        actualColor = '0;
        firstControls = '0;
        upperValid = '0;
        lowerValid = '0;
        upperSources = '0;
        lowerSources = '0;
        nextAssigned = assigned[depth];
        nextBaseColor = baseColor[depth];
        nextComponentIds = componentIds[depth];
        for (inputIndex = 0; inputIndex < LANES; inputIndex = inputIndex + 1) begin
            sourceOther = frameSources[depth][inputIndex*INDEX_WIDTH +: INDEX_WIDTH];
            neighbours[inputIndex] = (frontierFound || seedFound) && inputIndex < width &&
                frameValid[depth][inputIndex] &&
                ((((selectedVertex ^ INDEX_WIDTH'(1)) == INDEX_WIDTH'(inputIndex)) && sourceSelected != sourceOther) ||
                 (((sourceSelected >> 1) == (sourceOther >> 1)) &&
                  ((sourceSelected & 1) != (sourceOther & 1))));
            if (frontierFound && neighbours[inputIndex] && assigned[depth][inputIndex] &&
                baseColor[depth][inputIndex] == baseColor[depth][selectedVertex])
                graphConflict = 1'b1;
            actualColor[inputIndex] = baseColor[depth][inputIndex] ^
                componentFlip[depth][componentIds[depth][inputIndex*INDEX_WIDTH +: INDEX_WIDTH]];
            if (neighbours[inputIndex] && !assigned[depth][inputIndex]) begin
                nextAssigned[inputIndex] = 1'b1;
                nextBaseColor[inputIndex] = seedFound ? 1'b1 : ~baseColor[depth][selectedVertex];
                nextComponentIds[inputIndex*INDEX_WIDTH +: INDEX_WIDTH] =
                    seedFound ? componentCount[depth][INDEX_WIDTH-1:0] :
                    componentIds[depth][selectedVertex*INDEX_WIDTH +: INDEX_WIDTH];
            end
        end
        if (seedFound) begin
            nextAssigned[selectedVertex] = 1'b1;
            nextBaseColor[selectedVertex] = 1'b0;
            nextComponentIds[selectedVertex*INDEX_WIDTH +: INDEX_WIDTH] =
                componentCount[depth][INDEX_WIDTH-1:0];
        end

        for (inputIndex = 0; inputIndex < LANES; inputIndex = inputIndex + 1) begin
            if (inputIndex < width) begin
                for (outputIndex = 0; outputIndex < LANES; outputIndex = outputIndex + 1) begin
                    sourcePair = frameSources[depth][outputIndex*INDEX_WIDTH +: INDEX_WIDTH] >> 1;
                    if (outputIndex < width && frameValid[depth][outputIndex] &&
                        sourcePair == INDEX_WIDTH'(inputIndex >> 1) &&
                        actualColor[outputIndex] == ((inputIndex & 1) != 0))
                        firstControls[inputIndex] = frameSources[depth][outputIndex*INDEX_WIDTH];
                end
            end
        end
        for (pairIndex = 0; pairIndex < LANES / 2; pairIndex = pairIndex + 1) begin
            if (pairIndex < subnetWidth) begin
                upperValid[pairIndex] =
                    (frameValid[depth][2*pairIndex] && !actualColor[2*pairIndex]) ||
                    (frameValid[depth][2*pairIndex+1] && !actualColor[2*pairIndex+1]);
                lowerValid[pairIndex] =
                    (frameValid[depth][2*pairIndex] && actualColor[2*pairIndex]) ||
                    (frameValid[depth][2*pairIndex+1] && actualColor[2*pairIndex+1]);
                if (frameValid[depth][2*pairIndex] && !actualColor[2*pairIndex])
                    upperSources[pairIndex*INDEX_WIDTH +: INDEX_WIDTH] =
                        frameSources[depth][2*pairIndex*INDEX_WIDTH +: INDEX_WIDTH] >> 1;
                else if (frameValid[depth][2*pairIndex+1] && !actualColor[2*pairIndex+1])
                    upperSources[pairIndex*INDEX_WIDTH +: INDEX_WIDTH] =
                        frameSources[depth][(2*pairIndex+1)*INDEX_WIDTH +: INDEX_WIDTH] >> 1;
                if (frameValid[depth][2*pairIndex] && actualColor[2*pairIndex])
                    lowerSources[pairIndex*INDEX_WIDTH +: INDEX_WIDTH] =
                        frameSources[depth][2*pairIndex*INDEX_WIDTH +: INDEX_WIDTH] >> 1;
                else if (frameValid[depth][2*pairIndex+1] && actualColor[2*pairIndex+1])
                    lowerSources[pairIndex*INDEX_WIDTH +: INDEX_WIDTH] =
                        frameSources[depth][(2*pairIndex+1)*INDEX_WIDTH +: INDEX_WIDTH] >> 1;
            end
        end
        nextFlip = componentFlip[depth] + {{(LANES-2){1'b0}}, 2'b10};
        hasNextOrientation = componentCount[depth] > 1 && nextFlip != '0 &&
            (nextFlip >> componentCount[depth]) == '0;
    end

    // Disjoint register slices keep the 16-lane layout free of dynamic writes.
    // Heap nodes: root=0, width-8=1/2, width-4=3/4/5/6.
    function automatic integer small_node_base(input integer node);
        case (node)
            0: small_node_base = 0;
            1: small_node_base = 16;
            2: small_node_base = 56;
            3: small_node_base = 24;
            4: small_node_base = 36;
            5: small_node_base = 64;
            6: small_node_base = 76;
            default: small_node_base = 0;
        endcase
    endfunction

    generate if (LANES == 16) begin : fixed_control_writes
        wire initializeNonempty = state == INITIALIZE &&
            (|frameValid[depth]) && !invalidSource;
        wire broadcastWrite = initializeNonempty && width > 4 && frameSingleSource;
        for (genvar segment = 0; segment < 10; segment = segment + 1) begin : slice
            localparam integer NODE = segment < 6 ? segment / 2 : segment - 3;
            localparam integer NODE_WIDTH = NODE == 0 ? 16 : NODE < 3 ? 8 : 4;
            localparam integer NODE_BITS = NODE_WIDTH * (2 * $clog2(NODE_WIDTH) - 1);
            localparam integer SLICE_WIDTH = NODE_WIDTH == 4 ? 12 : NODE_WIDTH;
            localparam integer OFFSET = small_node_base(NODE) +
                ((segment < 6 && segment % 2 != 0) ? NODE_BITS - NODE_WIDTH : 0);
            localparam integer PARENT = (NODE == 3 || NODE == 4) ? 1 :
                (NODE == 5 || NODE == 6) ? 2 : NODE;
            always_ff @(posedge clk or posedge reset) begin
                if (reset)
                    workingControls[OFFSET +: SLICE_WIDTH] <= '0;
                else if (state == IDLE && startValid)
                    workingControls[OFFSET +: SLICE_WIDTH] <= '0;
                else if (broadcastWrite && frameNode[depth] == 0)
                    workingControls[OFFSET +: SLICE_WIDTH] <=
                        frameBroadcastControls[OFFSET +: SLICE_WIDTH];
                else begin
                    if (PARENT != 0) begin
                        if (broadcastWrite && frameNode[depth] == 3'(PARENT))
                            workingControls[OFFSET +: SLICE_WIDTH] <=
                                frameBroadcastControls[OFFSET-small_node_base(PARENT) +: SLICE_WIDTH];
                    end
                    if (NODE_WIDTH == 4) begin
                        if (initializeNonempty && width == 4 && frameNode[depth] == 3'(NODE))
                            workingControls[OFFSET +: SLICE_WIDTH] <= SLICE_WIDTH'(base4Controls);
                    end else if (state == BUILD_CHILDREN && frameNode[depth] == 3'(NODE)) begin
                        if (segment % 2 == 0)
                            workingControls[OFFSET +: SLICE_WIDTH] <= firstControls[SLICE_WIDTH-1:0];
                        else
                            workingControls[OFFSET +: SLICE_WIDTH] <= actualColor[SLICE_WIDTH-1:0];
                    end
                end
            end
        end
    end else begin : generic_control_writes
        always_ff @(posedge clk or posedge reset) begin
            if (reset)
                workingControls <= '0;
            else if (state == IDLE && startValid)
                workingControls <= '0;
            else if (state == INITIALIZE && (|frameValid[depth]) && !invalidSource) begin
                if (width == 4) begin
                    for (integer bitIndex = 0; bitIndex < 12; bitIndex = bitIndex + 1)
                        workingControls[int'(frameBase[depth])+bitIndex] <= base4Controls[bitIndex];
                end else if (width == 2) begin
                    workingControls[frameBase[depth]] <=
                        frameValid[depth][0] && frameSources[depth][0];
                    workingControls[frameBase[depth]+1] <=
                        frameValid[depth][1] && frameSources[depth][INDEX_WIDTH];
                end else if (frameSingleSource) begin
                    workingControls <= (workingControls & ~(frameControlMask << frameBase[depth])) |
                        (frameBroadcastControls << frameBase[depth]);
                end
            end else if (state == BUILD_CHILDREN) begin
                for (integer bitIndex = 0; bitIndex < LANES; bitIndex = bitIndex + 1) begin
                    if (bitIndex < width) begin
                        workingControls[int'(frameBase[depth])+bitIndex] <= firstControls[bitIndex];
                        workingControls[int'(frameBase[depth])+int'(width)+2*subnetControlWidth+bitIndex] <=
                            actualColor[bitIndex];
                    end
                end
            end
        end
    end endgenerate

    always_ff @(posedge clk or posedge reset) begin
        if (reset) begin
            state <= IDLE;
            depth <= '0;
            controls <= '0;
            routable <= 1'b0;
            searchCycles <= '0;
            backtrackCount <= '0;
        end else begin
            if (state != IDLE && state != OUTPUT_RESULT)
                searchCycles <= searchCycles + 1'b1;
            if (state == RETRY_ORIENTATION &&
                (speculativeOrientation[depth] || hasNextOrientation))
                backtrackCount <= backtrackCount + 1'b1;
            case (state)
                IDLE: begin
                    if (startValid && startReady) begin
                        frameValid[0] <= routeValid;
                        frameSources[0] <= sourceIndices;
                        if (LANES == 16)
                            frameNode[0] <= '0;
                        else
                            frameBase[0] <= '0;
                        depth <= '0;
                        state <= INITIALIZE;
                    end
                end
                INITIALIZE: begin
                    assigned[depth] <= '0;
                    expanded[depth] <= '0;
                    baseColor[depth] <= '0;
                    componentCount[depth] <= '0;
                    componentFlip[depth] <= '0;
                    waitingLower[depth] <= 1'b0;
                    speculativeOrientation[depth] <= 1'b0;
                    componentIds[depth] <= '0;
                    if (invalidSource) begin
                        state <= RETURN_FAILURE;
                    end else if (!(|frameValid[depth])) begin
                        state <= RETURN_SUCCESS;
                    end else if (width == 4) begin
                        state <= base4Legal ? RETURN_SUCCESS : RETURN_FAILURE;
                    end else if (width == 2) begin
                        state <= RETURN_SUCCESS;
                    end else if (frameSingleSource) begin
                        state <= RETURN_SUCCESS;
                    end else if (fixedOrientationLegal) begin
                        baseColor[depth] <= FIXED_COLOR;
                        speculativeOrientation[depth] <= 1'b1;
                        state <= BUILD_CHILDREN;
                    end else begin
                        state <= COLOR_GRAPH;
                    end
                end
                COLOR_GRAPH: begin
                    if (graphConflict) begin
                        state <= RETURN_FAILURE;
                    end else if (frontierFound) begin
                        expanded[depth][selectedVertex] <= 1'b1;
                        assigned[depth] <= nextAssigned;
                        baseColor[depth] <= nextBaseColor;
                        componentIds[depth] <= nextComponentIds;
                    end else if (seedFound) begin
                        assigned[depth] <= nextAssigned;
                        baseColor[depth] <= nextBaseColor;
                        componentIds[depth] <= nextComponentIds;
                        expanded[depth][selectedVertex] <= 1'b1;
                        componentCount[depth] <= componentCount[depth] + 1'b1;
                    end else begin
                        state <= BUILD_CHILDREN;
                    end
                end
                BUILD_CHILDREN: begin
                    savedLowerValid[depth] <= lowerValid;
                    savedLowerSources[depth] <= lowerSources;
                    waitingLower[depth] <= 1'b0;
                    frameValid[depth+1] <= upperValid;
                    frameSources[depth+1] <= upperSources;
                    if (LANES == 16)
                        frameNode[depth+1] <= (frameNode[depth] << 1) + 3'd1;
                    else
                        frameBase[depth+1] <= frameBase[depth] + BASE_WIDTH'(width);
                    depth <= depth + 1'b1;
                    state <= INITIALIZE;
                end
                PUSH_LOWER: begin
                    waitingLower[depth] <= 1'b1;
                    frameValid[depth+1] <= savedLowerValid[depth];
                    frameSources[depth+1] <= savedLowerSources[depth];
                    if (LANES == 16)
                        frameNode[depth+1] <= (frameNode[depth] << 1) + 3'd2;
                    else
                        frameBase[depth+1] <= frameBase[depth] + BASE_WIDTH'(width) + subnetControlWidth;
                    depth <= depth + 1'b1;
                    state <= INITIALIZE;
                end
                RETRY_ORIENTATION: begin
                    if (speculativeOrientation[depth]) begin
                        speculativeOrientation[depth] <= 1'b0;
                        baseColor[depth] <= '0;
                        state <= COLOR_GRAPH;
                    end else if (hasNextOrientation) begin
                        componentFlip[depth] <= nextFlip;
                        state <= BUILD_CHILDREN;
                    end else begin
                        state <= RETURN_FAILURE;
                    end
                end
                RETURN_SUCCESS: begin
                    if (depth == 0) begin
                        controls <= workingControls;
                        routable <= 1'b1;
                        state <= OUTPUT_RESULT;
                    end else begin
                        depth <= depth - 1'b1;
                        if (waitingLower[depth-1])
                            state <= RETURN_SUCCESS;
                        else
                            state <= PUSH_LOWER;
                    end
                end
                RETURN_FAILURE: begin
                    if (depth == 0) begin
                        controls <= '0;
                        routable <= 1'b0;
                        state <= OUTPUT_RESULT;
                    end else begin
                        depth <= depth - 1'b1;
                        state <= RETRY_ORIENTATION;
                    end
                end
                OUTPUT_RESULT: begin
                    if (resultReady)
                        state <= IDLE;
                end
                default: state <= IDLE;
            endcase
        end
    end
endmodule
