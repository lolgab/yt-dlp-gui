// Stress: several threads allocate while GC stops the world, so mutators hit the safepoint trap page.
@scala.scalanative.unsafe.extern
object Fix:
  def repro_gc_trap_fix(): Int = scala.scalanative.unsafe.extern

@main def main(args: String*): Unit =
  if args.contains("--fix") then println(s"fix=${Fix.repro_gc_trap_fix()}")
  val seconds = args.headOption.filter(_.forall(_.isDigit)).map(_.toInt).getOrElse(10)
  val end = System.currentTimeMillis() + seconds * 1000L
  @volatile var sink: AnyRef = null
  val threads = (1 to 4).map { i =>
    val t = new Thread(() => {
      var n = 0L
      while System.currentTimeMillis() < end do
        val a = new Array[Long](64 + (n % 4096).toInt)
        a(0) = n; sink = a; n += 1
    })
    t.start(); t
  }
  var gcs = 0
  while System.currentTimeMillis() < end do
    val big = new Array[Byte](1 << 20); sink = big
    if gcs % 50 == 0 then System.gc()
    gcs += 1
  threads.foreach(_.join())
  println(s"ok after $gcs rounds")
