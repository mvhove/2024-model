{ pkgs ? import <nixpkgs> { } }:
pkgs.mkShell {
  packages = [
    (pkgs.rWrapper.override { packages = with pkgs.rPackages; [ tidyverse data_table glmnet ]; })
  ];
}
