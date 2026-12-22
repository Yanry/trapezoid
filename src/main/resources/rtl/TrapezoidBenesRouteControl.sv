module TrapezoidBenesRouteControl #(
    parameter integer LANES = 128,
    parameter integer INDEX_WIDTH = $clog2(LANES),
    parameter integer STAGES = 2 * INDEX_WIDTH - 1,
    parameter integer CONTROL_WIDTH = LANES * STAGES,
    parameter integer SEARCH_PARALLELISM = LANES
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
    localparam integer SCAN = SEARCH_PARALLELISM == 0 ? LANES : SEARCH_PARALLELISM;
    localparam integer CHUNKS = LANES / SCAN;
    localparam integer CW = CHUNKS > 1 ? $clog2(CHUNKS) : 1;
    initial begin
        if (SCAN > LANES || LANES % SCAN != 0)
            $error("SEARCH_PARALLELISM must divide LANES");
    end
    typedef enum logic [3:0] {
        IDLE, INITIALIZE, COLOR_GRAPH, BUILD_CHILDREN, PUSH_LOWER,
        RETRY_ORIENTATION, RETURN_SUCCESS, RETURN_FAILURE, OUTPUT_RESULT
    } state_t;

    state_t state;
    reg [DEPTH_WIDTH-1:0] depth;
    reg [LANES-1:0] frameValid [0:INDEX_WIDTH-1];
    reg [LANES*INDEX_WIDTH-1:0] frameSources [0:INDEX_WIDTH-1];
    // Heap index of each recursive frame. No variable write offsets.
    reg [INDEX_WIDTH-1:0] frameNode [0:INDEX_WIDTH-1];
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
    integer broadcastLane;
    logic [INDEX_WIDTH-1:0] broadcastSource;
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
            case (depth)
                0: begin width = 5'd16; subnetWidth = 4'd8; end
                1: begin width = 5'd8; subnetWidth = 4'd4; end
                2: begin width = 5'd4; subnetWidth = 4'd2; end
                default: begin end
            endcase
        end
    end else begin : generic_layout
        always_comb begin
            width = (INDEX_WIDTH+1)'(LANES >> depth);
            subnetWidth = INDEX_WIDTH'(width >> 1);
        end
    end endgenerate

    // Select one window once, outside the input-lane loop. Subsequent
    // chunks retain earlier writes, including the original last-match priority.
    logic [CW-1:0] chunk;
    logic [LANES-1:0] partialControls;
    wire scanDone = (int'(chunk) + 1) * SCAN >= int'(width);
    wire [SCAN*INDEX_WIDTH-1:0] scanSources =
        frameSources[depth][int'(chunk)*SCAN*INDEX_WIDTH +: SCAN*INDEX_WIDTH];
    wire [SCAN-1:0] scanValid = frameValid[depth][int'(chunk)*SCAN +: SCAN];
    wire [SCAN-1:0] scanColors = actualColor[int'(chunk)*SCAN +: SCAN];

    always_ff @(posedge clk or posedge reset) begin
        if (reset) begin
            chunk <= '0;
            partialControls <= '0;
        end else if (state == BUILD_CHILDREN && !scanDone) begin
            chunk <= chunk + 1'b1;
            partialControls <= firstControls;
        end else begin
            chunk <= '0;
            partialControls <= '0;
        end
    end

    always_comb begin
        firstControls = partialControls;
        sourcePair = '0;
        for (integer portIndex = 0; portIndex < LANES; portIndex = portIndex + 1) begin
            for (outputIndex = 0; outputIndex < SCAN; outputIndex = outputIndex + 1) begin
                sourcePair = scanSources[outputIndex*INDEX_WIDTH +: INDEX_WIDTH] >> 1;
                if (portIndex < width && outputIndex < width && scanValid[outputIndex] &&
                    sourcePair == INDEX_WIDTH'(portIndex >> 1) &&
                    scanColors[outputIndex] == ((portIndex & 1) != 0))
                    firstControls[portIndex] = scanSources[outputIndex*INDEX_WIDTH];
            end
        end
    end

    always_comb begin
        selectedVertex = 0;
        frontierFound = 1'b0;
        seedFound = 1'b0;
        invalidSource = (LANES == 16 && int'(depth) > 2);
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
        neighbours = '0;
        graphConflict = 1'b0;
        actualColor = '0;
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

    // Preorder control layout: first switches, upper, lower, last switches.
    // All indices below are elaboration constants. Width four owns its whole
    // 12-bit base case, larger nodes own only their first and last stages.
    function automatic integer node_base(input integer level, input integer position);
        integer w;
        node_base = 0;
        w = LANES;
        for (integer step = level - 1; step >= 0; step = step - 1) begin
            node_base = node_base + w;
            w = w / 2;
            if (((position >> step) & 1) != 0)
                node_base = node_base + w * (2 * $clog2(w) - 1);
        end
    endfunction

    wire initializeNonempty = state == INITIALIZE && (|frameValid[depth]) && !invalidSource;
    wire broadcastWrite = initializeNonempty && width > 4 && frameSingleSource;
    wire [INDEX_WIDTH-1:0] currentNode = frameNode[depth];
    generate if (LANES == 2) begin : two_ports
        always_ff @(posedge clk or posedge reset) begin
            if (reset) workingControls <= '0;
            else if (state == IDLE && startValid) workingControls <= '0;
            else if (initializeNonempty)
                workingControls <= {frameValid[depth][1] && frameSources[depth][INDEX_WIDTH],
                                    frameValid[depth][0] && frameSources[depth][0]};
        end
    end else begin : fixed_control_writes
        for (genvar lev = 0; lev < INDEX_WIDTH-1; lev++) begin : level
            localparam integer W = LANES >> lev;
            localparam integer N = 1 << lev;
            localparam integer BITS = W * (2 * $clog2(W) - 1);
            for (genvar pos = 0; pos < N; pos++) begin : node
                localparam integer BASE = node_base(lev, pos);
                wire selected = currentNode == INDEX_WIDTH'(N-1+pos);
                // A broadcast clears its entire subtree, including stale
                // choices from earlier orientations. Only the all-upper path
                // has nonzero selects. Each ancestor is a constant decode.
                wire [lev:0] clearSubtree;
                wire [lev:0] onUpperPath;
                for (genvar anc = 0; anc <= lev; anc++) begin : ancestor
                    localparam integer DROP = lev - anc;
                    localparam integer PARENT = (1 << anc) - 1 + (pos >> DROP);
                    assign clearSubtree[anc] = broadcastWrite && currentNode == INDEX_WIDTH'(PARENT);
                    assign onUpperPath[anc] = clearSubtree[anc] && (((pos >> DROP) << DROP) == pos);
                end
                wire [INDEX_WIDTH-1:0] src = broadcastSource >> (lev - int'(depth));
                wire [W-1:0] first;
                for (genvar pair = 0; pair < W/2; pair++) begin : broadcast_pair
                    assign first[2*pair +: 2] = {1'b0, (|onUpperPath) && src == INDEX_WIDTH'(2*pair+1)};
                end
                wire [1:0] center = {2{(|onUpperPath) && src[1]}};
                if (W == 4) begin : leaf
                    always_ff @(posedge clk or posedge reset) begin
                        if (reset) workingControls[BASE +: 12] <= '0;
                        else if (state == IDLE && startValid) workingControls[BASE +: 12] <= '0;
                        else if (|clearSubtree)
                            workingControls[BASE +: 12] <= {6'b0, center, first};
                        else if (initializeNonempty && selected)
                            workingControls[BASE +: 12] <= base4Controls;
                    end
                end else begin : branch
                    localparam integer LAST = BASE + BITS - W;
                    always_ff @(posedge clk or posedge reset) begin
                        if (reset) begin
                            workingControls[BASE +: W] <= '0;
                            workingControls[LAST +: W] <= '0;
                        end else if (state == IDLE && startValid) begin
                            workingControls[BASE +: W] <= '0;
                            workingControls[LAST +: W] <= '0;
                        end else if (|clearSubtree) begin
                            workingControls[BASE +: W] <= first;
                            workingControls[LAST +: W] <= '0;
                        end else if (state == BUILD_CHILDREN && scanDone && selected) begin
                            workingControls[BASE +: W] <= firstControls[W-1:0];
                            workingControls[LAST +: W] <= actualColor[W-1:0];
                        end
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
                        frameNode[0] <= '0;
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
                BUILD_CHILDREN: if (scanDone) begin
                    savedLowerValid[depth] <= lowerValid;
                    savedLowerSources[depth] <= lowerSources;
                    waitingLower[depth] <= 1'b0;
                    frameValid[depth+1] <= upperValid;
                    frameSources[depth+1] <= upperSources;
                    frameNode[depth+1] <= (frameNode[depth] << 1) + INDEX_WIDTH'(1);
                    depth <= depth + 1'b1;
                    state <= INITIALIZE;
                end
                PUSH_LOWER: begin
                    waitingLower[depth] <= 1'b1;
                    frameValid[depth+1] <= savedLowerValid[depth];
                    frameSources[depth+1] <= savedLowerSources[depth];
                    frameNode[depth+1] <= (frameNode[depth] << 1) + INDEX_WIDTH'(2);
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
