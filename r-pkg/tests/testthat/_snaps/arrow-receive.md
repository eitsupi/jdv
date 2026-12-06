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
      .Call(init, kept, 0L, 0L, NULL)
    Condition
      Error:
      ! fixture destination must be empty

