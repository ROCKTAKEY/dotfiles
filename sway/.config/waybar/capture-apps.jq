def capture_type:
    (.["media.class"] // "") as $class
    | if $class | startswith("Stream/Input/Video") then "映像"
      elif ($class | startswith("Stream/Input/Audio"))
           and ((.["stream.monitor"] | tostring) != "true") then "マイク"
      else empty end;

INDEX(.[] | select(.type == "PipeWire:Interface:Client"); .id) as $clients
| [.[] | select(.type == "PipeWire:Interface:Node" and .info.state == "running")
   | .info.props
   | capture_type as $kind
   | $clients[(.["client.id"] | tostring)].info.props as $client
   | {kind: $kind, app: (.["application.name"] // $client["application.name"]
                         // .["application.process.binary"] // $client["application.process.binary"]
                         // .["node.name"] // "不明")}]
| group_by(.kind)
| map(. as $group | $group[0].kind + " " + (map(.app) | unique | join(", ")))
| {text: join("  ")}
