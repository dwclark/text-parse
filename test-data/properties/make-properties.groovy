def sb = new StringBuilder()
1000.times { i ->
    sb.append(i % 2 == 0 ? "#" : "!")
    sb.append("  ${i} ${UUID.randomUUID()} ${UUID.randomUUID()} ${UUID.randomUUID()}\n")
}
sb.append("foo=bar")
new File('mostly_comments.properties').text = sb.toString()
