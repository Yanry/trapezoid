package trapezoid

import spinal.core._

/** One synchronous 1R/1W store for both TrGT prefetch group contexts.
  * Slot numbering is unchanged: high bits select the former bank, low bits
  * select its word. Keep this mapping for non-power-of-two bank depths too.
  */
class TrGtPrefetchLineRam(width: Int, banks: Int, bankDepth: Int) extends Component {
  require(width > 0 && banks > 0 && bankDepth >= 2)
  private val capacity = banks * bankDepth
  private val slotWidth = scala.math.max(1, log2Up(capacity))
  private val bankAddressWidth = log2Up(bankDepth)
  private val memoryAddressWidth = log2Up(2 * capacity)
  val io = new Bundle {
    val readEnable = in Bool()
    val readGroup = in Bool()
    val readSlot = in UInt(slotWidth bits)
    val readData = out Bits(width bits)
    val writeEnable = in Bool()
    val writeGroup = in Bool()
    val writeSlot = in UInt(slotWidth bits)
    val writeData = in Bits(width bits)
  }
  private def address(group: Bool, slot: UInt): UInt = {
    if ((capacity & (capacity - 1)) == 0 && (bankDepth & (bankDepth - 1)) == 0) {
      (group.asBits ## slot.asBits).asUInt.resize(memoryAddressWidth)
    } else {
      val bank = slot >> bankAddressWidth
      val word = slot(bankAddressWidth - 1 downto 0)
      (group.asUInt.resize(memoryAddressWidth) * capacity +
        bank.resize(memoryAddressWidth) * bankDepth +
        word.resize(memoryAddressWidth)).resize(memoryAddressWidth)
    }
  }
  val memory = new TrapezoidSyncSram(width, 2 * capacity, ramStyle = "block")
  memory.io.read_enable := io.readEnable
  memory.io.read_address := address(io.readGroup, io.readSlot)
  io.readData := memory.io.read_data
  memory.io.write_enable := io.writeEnable
  memory.io.write_address := address(io.writeGroup, io.writeSlot)
  memory.io.write_data := io.writeData
}
