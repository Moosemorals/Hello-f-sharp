to_entries
| sort_by([-(.key | length), .key])
| .[]
| "        cr \(.key | @json) [ \(.value.codepoints | map(tostring) | join("; ")) ]"
