sub EXPORT(**@keys) {
    die "not exported: @keys.join(', ')" if @keys;
    Map.new
}

unit module UseXCompExport;
