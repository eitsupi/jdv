# an unavailable producer package is reported as unsupported

    Code
      .jdv_sequential_acquire(arrow_object)
    Condition
      Error:
      ! Viewing Arrow data requires the arrow package, which is not available.

---

    Code
      .jdv_sequential_acquire(stream_object)
    Condition
      Error:
      ! Sequential views require the optional nanoarrow package.

---

    Code
      .jdv_sequential_acquire(polars_object)
    Condition
      Error:
      ! Viewing Polars data requires the polars package, which is not available.

# Polars LazyFrames run when they are registered

    Code
      register_view(missing)
    Condition
      Error:
      ! <polars error>

# Polars without the internal exporter is unsupported

    Code
      .jdv_sequential_acquire(frame)
    Condition
      Error:
      ! polars <version> cannot export data to jdv. Install a newer version of polars.

# stream receivers own and release what the producer wrote

    Code
      .jdv_stream_receive(function(receiver) {
        write(receiver)
        stop("producer failed after export")
      })
    Condition
      Error:
      ! producer failed after export

---

    Code
      .jdv_stream_receive(function(receiver) NULL)
    Condition
      Error:
      ! The Arrow producer did not export a stream.

---

    Code
      .jdv_stream_receive(function(receiver) {
        kept <<- receiver
        write(receiver)
        stop("producer failed after keeping the receiver")
      })
    Condition
      Error:
      ! producer failed after keeping the receiver

---

    Code
      .Call(init, kept, 0L, 0L, NULL)
    Condition
      Error:
      ! fixture destination must be empty

---

    Code
      .jdv_stream_receive(function(receiver) {
        write(receiver)
        .jdv_stream_cleanup()
      })
    Condition
      Error:
      ! Arrow cleanup was requested during this operation.

