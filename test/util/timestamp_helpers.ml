let rfc3339_of_int unix_timestamp =
  let ptime_of_int t =
    t |> Ptime.Span.of_int_s |> Ptime.of_span |> Option.get
  in
  Ptime.to_rfc3339 ~tz_offset_s:0 (ptime_of_int unix_timestamp)
