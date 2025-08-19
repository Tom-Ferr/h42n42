FROM ocaml/opam:debian-ocaml-4.08-afl

RUN sudo apt update
RUN sudo apt install nodejs npm -y
RUN sudo apt install zlib1g-dev -y
RUN sudo apt install libgmp-dev -y
RUN sudo apt install pkg-config -y
RUN sudo apt install libpcre3-dev libsqlite3-dev -y
# RUN sudo apt install postgresql ruby-sass -y

ENV OPAMSOLVERTIMEOUT=300
RUN opam update
RUN opam upgrade
RUN opam install ocsipersist-sqlite-config eliom
# RUN opam install ocsigen-start

WORKDIR ./app
COPY ./src .

RUN /bin/bash -c 'eval $(opam env) && make'

RUN make

EXPOSE 8080

CMD ["make", "test.byte"]


# docker run -it --rm -v ./src:/home/opam -p 8080:8080 o2
# eliom-distillery -name simple_client -template basic.ppx -y